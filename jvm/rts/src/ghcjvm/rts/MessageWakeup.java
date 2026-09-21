// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Wake a blocked fiber onto the owner's run queue (W0.7 / WE-3).
 *
 * <p>On a {@link FiberState#DONE} target the owner refuses (ready refuses DONE).
 */
public record MessageWakeup(Fiber target) implements Message {
  public MessageWakeup {
    if (target == null) {
      throw new NullPointerException("target");
    }
  }
}
