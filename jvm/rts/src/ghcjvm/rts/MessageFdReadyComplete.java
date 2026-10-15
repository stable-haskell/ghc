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
 */
public record MessageFdReadyComplete(Fiber target, Object token, int result, int errno)
    implements Message {
  public MessageFdReadyComplete {
    if (target == null) {
      throw new NullPointerException("target");
    }
    if (token == null) {
      throw new NullPointerException("token");
    }
  }
}
