// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * How a blocked wait responds to asynchronous cancel (W0.7).
 *
 * <p>Read together with {@link Fiber#mask} by the owner cancel path /
 * {@link AsyncHarness}; do not infer interruptibility from
 * {@code blockedOn != null} alone.
 */
public enum Interruptibility {
  /** Cancel must not unlink; return {@link CancelResult#NOT_INTERRUPTIBLE}. */
  UNINTERRUPTIBLE,
  /** Cancel may unlink when the fiber mask permits. */
  INTERRUPTIBLE,
  /**
   * Safe FFI later: cancel is deferred until the foreign call returns.
   * Declared now so {@link AsyncHarness} can name the case.
   */
  DEFERRED_TO_CALL_RETURN
}
