// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Blocked-indefinitely notice delivered through {@link Waker#postToOwner}
 * (W0.7 / WE-3). Ownership apply is Goal 0023 / Goal 0012.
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
