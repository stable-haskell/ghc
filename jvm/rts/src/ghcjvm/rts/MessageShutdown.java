// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Capability / scheduler shutdown notice (W0.7 / WE-3).
 *
 * <p>{@link Scheduler} shutdown must apply or explicitly fail every undrained
 * message before the capability stops; dropping the inbox is not defined.
 * {@code target} is the fiber the owner must settle (e.g. a throwTo sender to
 * release). Apply is Goal 0023.
 *
 * <p>See Note [B3 RTS Message Wakeup Hot-Path Budget] in {@link Message}: the
 * hot constructor keeps only the null-check branch; refusal construction and
 * diagnostic rendering live in the cold {@code rejectNullTarget} / {@code
 * describe} builders below.
 */
public record MessageShutdown(Fiber target) implements Message {
  public MessageShutdown {
    if (target == null) {
      throw rejectNullTarget();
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
   * Cold diagnostic renderer (See Note [B3 RTS Message Wakeup Hot-Path
   * Budget]): the only string concatenation in this record, kept out of the
   * hot constructor and accessor. Output byte-identical to the generated
   * record rendering.
   */
  private static String describe(Fiber target) {
    return "MessageShutdown[target=" + target + "]";
  }

  @Override
  public String toString() {
    return describe(target);
  }
}
