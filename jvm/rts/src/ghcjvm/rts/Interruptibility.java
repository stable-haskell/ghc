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
  DEFERRED_TO_CALL_RETURN;

  /*
   * Note [B3 cached enum projection]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Hot cancel/wake paths compare interruptibility by reference (`==`:
   * one instruction, zero allocation). They must never call `values()`
   * (which clones the array per call) or `valueOf` (a map/hash lookup) on
   * the hot path. The cached `VALUES` table plus the total `fromOrdinal`
   * projection below exist so the rare ordinal-driven reader pays one
   * array load instead of a fresh `values()` clone; the stored ordinals
   * only ever name the three declared modes, so the projection is total.
   * INV-RTS-002 holds: masking and delivery verdicts are unchanged.
   */
  /** Cached enum projection (see Note above; never `values()` on a hot path). */
  static final Interruptibility[] VALUES = values();

  /**
   * Total ordinal projection over {@link #VALUES} (see Note above).
   * Fails closed with {@link IllegalArgumentException} on a wild ordinal.
   */
  static Interruptibility fromOrdinal(int ordinal) {
    if (ordinal < 0 || ordinal >= VALUES.length) {
      throw new IllegalArgumentException("wild Interruptibility ordinal " + ordinal);
    }
    return VALUES[ordinal];
  }
}
