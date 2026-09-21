// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Named fiber run states for the wait/wake ownership model (W0.7).
 *
 * <p>{@link Fiber#state} stores the current value. {@link Fiber#park} writes
 * {@link #BLOCKED}; owner wake/cancel apply write {@link #READY} (or
 * {@link #DONE}). Guard atomicity refinement is Goal 0023 / W1.2.
 */
public enum FiberState {
  RUNNING,
  BLOCKED,
  READY,
  DONE
}
