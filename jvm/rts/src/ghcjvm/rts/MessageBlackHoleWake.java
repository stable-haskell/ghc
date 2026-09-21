// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Black-hole update wake (W0.7 / WE-3 / W1.7).
 *
 * <p>{@code token} is the park cancel token ({@link WaitEdge} for
 * {@link WaitEdge.Kind#BLACK_HOLE}). On DONE the owner refuses like
 * {@link MessageWakeup}.
 */
public record MessageBlackHoleWake(Fiber target, Object token) implements Message {
  public MessageBlackHoleWake {
    if (target == null) {
      throw new NullPointerException("target");
    }
    if (token == null) {
      throw new NullPointerException("token");
    }
  }
}
