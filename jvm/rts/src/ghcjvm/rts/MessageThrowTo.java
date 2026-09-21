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
 */
public record MessageThrowTo(
    Fiber target, Fiber sender, HsException exception, boolean maskAware) implements Message {
  public MessageThrowTo {
    if (target == null) {
      throw new NullPointerException("target");
    }
    if (sender == null) {
      throw new NullPointerException("sender");
    }
    if (exception == null) {
      throw new NullPointerException("exception");
    }
  }
}
