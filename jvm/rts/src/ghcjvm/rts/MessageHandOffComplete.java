// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Value hand-off completion notice (W0.7 / WE-3 / W1.3).
 *
 * <p>{@code token} is the park cancel token for ABA checks. {@code payloadSlot}
 * identifies where the owner (or prior foreign write under the shared lock)
 * left the handed-off value — typically a register index boxed as
 * {@link Integer}, or a wait-kind-specific slot object. Apply is Goal 0023.
 */
public record MessageHandOffComplete(Fiber target, Object token, Object payloadSlot)
    implements Message {
  public MessageHandOffComplete {
    if (target == null) {
      throw new NullPointerException("target");
    }
    if (token == null) {
      throw new NullPointerException("token");
    }
  }
}
