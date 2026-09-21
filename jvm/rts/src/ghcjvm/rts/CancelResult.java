// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Result of {@link Blocker#cancel(Fiber, Object)} (W0.7 / WE-5).
 *
 * <p>{@link #LOST} means the blocking operation already completed. The owner
 * must not unlink and must not undo the hand-off. Deliver any async exception
 * as for a READY fiber (queued to the next safe point). A harness cancel that
 * returns {@code LOST} is followed by delivery of the value that caused the
 * loss.
 */
public enum CancelResult {
  /** Unlinked; the wait did not complete. */
  REMOVED,
  /** Hand-off already completed — do not undo. */
  LOST,
  /** Mask or blocker kind forbids unlink. */
  NOT_INTERRUPTIBLE
}
