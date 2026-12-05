// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Asynchronous exception delivery request via {@link Waker#postToOwner} (W0.7).
 *
 * <p>{@code sender} is the throwing fiber; the owner always releases it
 * (including when {@code target} is already {@link FiberState#DONE}) and does
 * not enqueue a DONE target. {@code maskAware} is true when delivery must
 * honour the target's mask / {@link Interruptibility} (normal {@code throwTo});
 * false for mask-bypassing internal kills once Goal 0023 names them.
 *
 * <p>See Note [B3 RTS Message Wakeup Hot-Path Budget] in {@link Message}: the
 * hot constructor keeps only null-check branches; refusal construction and
 * diagnostic rendering live in the cold {@code rejectNull*} / {@code
 * describe} builders below. Components, order, and nullability are unchanged
 * (INV-RTS-002).
 */
public record MessageThrowTo(
    Fiber target, Fiber sender, HsException exception, boolean maskAware) implements Message {
  public MessageThrowTo {
    if (target == null) {
      throw rejectNullTarget();
    }
    if (sender == null) {
      throw rejectNullSender();
    }
    if (exception == null) {
      throw rejectNullException();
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
  private static NullPointerException rejectNullSender() {
    return new NullPointerException("sender");
  }

  /**
   * Cold refusal builder (See Note [B3 RTS Message Wakeup Hot-Path Budget]):
   * the exception object lives out of line so the hot constructor pays zero
   * {@code new} on the success path. Message verbatim.
   */
  private static NullPointerException rejectNullException() {
    return new NullPointerException("exception");
  }

  /**
   * Cold diagnostic renderer (See Note [B3 RTS Message Wakeup Hot-Path
   * Budget]): the only string concatenation in this record, kept out of the
   * hot constructor and accessors. Output byte-identical to the generated
   * record rendering.
   */
  private static String describe(
      Fiber target, Fiber sender, HsException exception, boolean maskAware) {
    return "MessageThrowTo[target="
        + target
        + ", sender="
        + sender
        + ", exception="
        + exception
        + ", maskAware="
        + maskAware
        + "]";
  }

  @Override
  public String toString() {
    return describe(target, sender, exception, maskAware);
  }
}
