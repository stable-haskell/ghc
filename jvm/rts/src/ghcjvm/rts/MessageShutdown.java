// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Capability / scheduler shutdown notice (W0.7 / WE-3).
 *
 * <p>{@link Scheduler} shutdown must apply or explicitly fail every undrained
 * message before the capability stops; dropping the inbox is not defined.
 * {@code target} is the fiber the owner must settle (e.g. a throwTo sender to
 * release). Apply is Goal 0023.
 */
public record MessageShutdown(Fiber target) implements Message {
  public MessageShutdown {
    if (target == null) {
      throw new NullPointerException("target");
    }
  }
}
