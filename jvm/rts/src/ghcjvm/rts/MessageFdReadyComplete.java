// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * fdReady-safe tri-state completion for one parked fiber (Goal
 * 0024 fdReady row): the C {@code fdReady} result (1 ready, 0
 * timeout, -1 failure) plus the captured errno (meaningful on -1
 * only; timeout/ready leave errno untouched, exactly like C).
 *
 * <p>{@code token} is the park cancel token ({@link WaitEdge}
 * object identity, WE-9) so the owner rejects ABA wakes. The
 * owner delivers {@code result} into {@code w[0]} and records
 * {@code errno} into the target's device cell on -1.
 *
 * <p>See Note [B3 RTS Message Wakeup Hot-Path Budget] in {@link Message}: the
 * hot constructor keeps only null-check branches; refusal construction and
 * diagnostic rendering live in the cold {@code rejectNull*} / {@code
 * describe} builders below.
 */
public record MessageFdReadyComplete(Fiber target, Object token, int result, int errno)
    implements Message {
  public MessageFdReadyComplete {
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
  private static String describe(Fiber target, Object token, int result, int errno) {
    return "MessageFdReadyComplete[target="
        + target
        + ", token="
        + token
        + ", result="
        + result
        + ", errno="
        + errno
        + "]";
  }

  @Override
  public String toString() {
    return describe(target, token, result, errno);
  }
}
