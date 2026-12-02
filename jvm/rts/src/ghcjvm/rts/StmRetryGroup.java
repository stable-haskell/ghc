// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Shared claim state for one multi-TVar STM retry park (D-028 family).
 *
 * <p>Frozen family-local contract: one retry park keeps DISTINCT per-TVar
 * {@code RESOURCE_TO_WAITER} edges (correct {@code edge.resource}) but a
 * single canonical protocol token (the first edge). Every linked
 * {@link TVar.Watch} captures this group plus the canonical token, and every
 * wake uses the captured token — never a late {@link Fiber#waitToken} read.
 * The first {@code OPEN} to {@code WAKE_CLAIMED} transition claims the retry
 * exactly once; cancel moves {@code OPEN} to {@code CANCELLED}. {@link RtsLock}
 * is the sole linearization guard: no group-lock-to-{@code RtsLock} ordering
 * is introduced (this object takes no other lock) and no new JMM modes are
 * added (plain fields guarded by {@link RtsLock#LOCK}).
 *
 * <p>See Note [TVar Commit-to-Wake Lock Order and Watcher Census] in
 * {@link TVar} for the {@code commitLock -> RtsLock -> edge} acquisition
 * order this claim protocol nests inside (this object takes no other lock,
 * so no reverse edge exists).
 */
final class StmRetryGroup {
  private enum State {
    OPEN,
    WAKE_CLAIMED,
    CANCELLED
  }

  private State state = State.OPEN;
  private final Fiber fiber;
  private final WaitEdge canonical;

  StmRetryGroup(Fiber fiber, WaitEdge canonical) {
    if (fiber == null || canonical == null) {
      throw new NullPointerException("StmRetryGroup(fiber, canonical)");
    }
    this.fiber = fiber;
    this.canonical = canonical;
  }

  /** Owning fiber of the retry park. */
  Fiber fiber() {
    return fiber;
  }

  /** Protocol token for the entire retry (the first / canonical edge). */
  WaitEdge canonical() {
    return canonical;
  }

  /**
   * Claim the retry for exactly one wake ({@code OPEN} to {@code WAKE_CLAIMED}).
   * Returns false when another write already claimed it or cancel won.
   */
  boolean tryClaimWake() {
    synchronized (RtsLock.LOCK) {
      if (state != State.OPEN) {
        return false;
      }
      state = State.WAKE_CLAIMED;
      return true;
    }
  }

  /**
   * Abandon the retry ({@code OPEN} to {@code CANCELLED}). Returns false when
   * a wake already claimed it — the claimed wake (and its {@code AWAKE}
   * canonical edge) must survive.
   */
  boolean tryCancel() {
    synchronized (RtsLock.LOCK) {
      if (state != State.OPEN) {
        return false;
      }
      state = State.CANCELLED;
      return true;
    }
  }

  /** True once cancel abandoned this retry (under {@link RtsLock#LOCK}). */
  boolean isCancelled() {
    synchronized (RtsLock.LOCK) {
      return state == State.CANCELLED;
    }
  }
}
