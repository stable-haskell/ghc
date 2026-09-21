// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Named fiber run states for the wait/wake ownership model (W0.7).
 *
 * <p>Storage and transitions are Goal 0023. This enum freezes the names so
 * {@link Fiber#park} documentation and the ownership table can refer to them
 * without inventing ad-hoc strings.
 */
public enum FiberState {
  RUNNING,
  BLOCKED,
  READY,
  DONE
}
