// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * D2 single shared-object lock for wait/wake critical sections (W0.7).
 *
 * <p>Operator D2: Option 4 fiber ownership from day one, with Option 2's one
 * RTS lock as the first implementation of every object lock in the WD-4 table.
 * All shared wait resources (MVar, black-hole, throwTo sender queue, …) take
 * this monitor for their link / payload / cancel critical sections until a
 * later goal subdivides locks.
 *
 * <p><b>Release/acquire edge (INV-RTS-004 / WE-2):</b> a foreign carrier's write
 * of result registers and resume {@link Info} happens under {@link #LOCK}; the
 * happens-before edge to the owner's later read is either (a) the unlock of
 * {@code LOCK} after that write, or (b) the owner's acquisition of the
 * {@link Message} that was published via {@link Waker#postToOwner} while the
 * same lock was held. Goal 0023 must not silently replace this edge.
 *
 * <p>See Note [TVar Commit-to-Wake Lock Order and Watcher Census] in
 * {@link TVar}: this lock is the middle node of the
 * {@code commitLock -> RtsLock -> edge} order (nests inside per-TVar commit
 * locks, never the reverse; {@link WaitEdge} settlement never blocks).
 */
public final class RtsLock {
  /** Sole shared monitor for D2's first implementation. */
  public static final Object LOCK = new Object();

  private RtsLock() {}
}
