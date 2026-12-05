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
  DONE;

  /*
   * Note [B3 cached enum projection]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Hot fiber/scheduling paths compare states by reference (`==`, `!=`:
   * one instruction, zero allocation). They must never call `values()`
   * (which clones the array per call) or `valueOf` (a map/hash lookup) on
   * the hot path. The cached `VALUES` table plus the total `fromOrdinal`
   * projection below exist so the rare ordinal-driven reader (diagnostics,
   * audits) pays one array load instead of a fresh `values()` clone; the
   * stored ordinals only ever name the four declared states, so the
   * projection is total. INV-RTS-001 holds: no scheduling state moved.
   */
  /** Cached enum projection (see Note above; never `values()` on a hot path). */
  static final FiberState[] VALUES = values();

  /**
   * Total ordinal projection over {@link #VALUES} (see Note above).
   * Fails closed with {@link IllegalArgumentException} on a wild ordinal.
   */
  static FiberState fromOrdinal(int ordinal) {
    if (ordinal < 0 || ordinal >= VALUES.length) {
      throw new IllegalArgumentException("wild FiberState ordinal " + ordinal);
    }
    return VALUES[ordinal];
  }
}
