// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Blocked-indefinitely notice delivered through {@link Waker#postToOwner}
 * (W0.7 / WE-3).
 *
 * <p>Message shape only. Detection and HRP ownership apply are Goal 0012;
 * this freeze claims no blocked-indefinitely behaviour from Java weak
 * references (INV-HEAP-003).
 *
 * <p>Exact-token close: {@code token} carries the exact {@code (fiber,
 * WaitEdge)} identity when the producer tracks it; the owner applies the
 * close only on identity match and otherwise refuses the stale message
 * without effect (mirroring {@code applyWake}). A {@code null} token
 * selects the legacy unconditional path (generic compatibility for
 * producers that predate token tracking).
 *
 * <p>See Note [B3 RTS Message Wakeup Hot-Path Budget] in {@link Message}: the
 * hot constructors keep only null-check branches; refusal construction and
 * diagnostic rendering live in the cold {@code rejectNull*} / {@code
 * describe} builders below.
 */
public record MessageBlockedIndefinitely(Fiber target, HsException exception, Object token)
    implements Message {
  /**
   * Legacy compatibility: a tokenless close selects the unconditional
   * apply path. New producers must pass the exact token; this form
   * exists only for generic callers that predate token tracking.
   */
  public MessageBlockedIndefinitely(Fiber target, HsException exception) {
    this(target, exception, null);
  }

  public MessageBlockedIndefinitely {
    if (target == null) {
      throw rejectNullTarget();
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
  private static NullPointerException rejectNullException() {
    return new NullPointerException("exception");
  }

  /**
   * Cold diagnostic renderer (See Note [B3 RTS Message Wakeup Hot-Path
   * Budget]): the only string concatenation in this record, kept out of the
   * hot constructors and accessors. Output byte-identical to the generated
   * record rendering.
   */
  private static String describe(Fiber target, HsException exception, Object token) {
    return "MessageBlockedIndefinitely[target="
        + target
        + ", exception="
        + exception
        + ", token="
        + token
        + "]";
  }

  @Override
  public String toString() {
    return describe(target, exception, token);
  }
}
