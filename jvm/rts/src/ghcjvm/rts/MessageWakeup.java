// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Wake a blocked fiber onto the owner's run queue (W0.7 / WE-3).
 *
 * <p>{@code token} is the park cancel token ({@link WaitEdge} object identity,
 * WE-9) so the owner can reject ABA wakes after a later park. On a
 * {@link FiberState#DONE} target the owner refuses (ready refuses DONE).
 */
public record MessageWakeup(Fiber target, Object token) implements Message {
  public MessageWakeup {
    if (target == null) {
      throw new NullPointerException("target");
    }
    if (token == null) {
      throw new NullPointerException("token");
    }
  }
}
