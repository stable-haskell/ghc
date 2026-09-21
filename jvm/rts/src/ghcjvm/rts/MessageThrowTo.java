// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Asynchronous exception delivery request via {@link Waker#postToOwner} (W0.7).
 *
 * <p>On a {@link FiberState#DONE} target the owner still releases the sender and
 * does not enqueue the target.
 */
public record MessageThrowTo(Fiber target, HsException exception) implements Message {
  public MessageThrowTo {
    if (target == null) {
      throw new NullPointerException("target");
    }
    if (exception == null) {
      throw new NullPointerException("exception");
    }
  }
}
