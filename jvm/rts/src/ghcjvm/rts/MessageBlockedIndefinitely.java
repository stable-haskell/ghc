// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Blocked-indefinitely notice delivered through {@link Waker#postToOwner}
 * (W0.7 / WE-3).
 *
 * <p>Message shape only. Detection and HRP ownership apply are Goal 0012;
 * this freeze claims no blocked-indefinitely behaviour from Java weak
 * references (INV-HEAP-003).
 */
public record MessageBlockedIndefinitely(Fiber target, HsException exception) implements Message {
  public MessageBlockedIndefinitely {
    if (target == null) {
      throw new NullPointerException("target");
    }
    if (exception == null) {
      throw new NullPointerException("exception");
    }
  }
}
