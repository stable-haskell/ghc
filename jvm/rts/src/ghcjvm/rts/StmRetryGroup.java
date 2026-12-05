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

  /**
   * Cold refusal builder (See Note [B3 ThrowTo-Stm Inline Budget] in {@link
   * Stm}): the exception object lives out of line so the constructor pays
   * zero {@code new} on the success path. Message verbatim.
   */
  private static NullPointerException rejectNullGroup() {
    return new NullPointerException("StmRetryGroup(fiber, canonical)");
  }

  StmRetryGroup(Fiber fiber, WaitEdge canonical) {
    if (fiber == null || canonical == null) {
      throw rejectNullGroup();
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
      return tryClaimWakeUnderLock();
    }
  }

  /**
   * Abandon the retry ({@code OPEN} to {@code CANCELLED}). Returns false when
   * a wake already claimed it — the claimed wake (and its {@code AWAKE}
   * canonical edge) must survive.
   */
  boolean tryCancel() {
    synchronized (RtsLock.LOCK) {
      return tryCancelUnderLock();
    }
  }

  /** True once cancel abandoned this retry (under {@link RtsLock#LOCK}). */
  boolean isCancelled() {
    synchronized (RtsLock.LOCK) {
      return isCancelledUnderLock();
    }
  }

  /*
   * B3 inline budget: See Note [B3 ThrowTo-Stm Inline Budget] in {@link
   * Stm}. Refusal allocation lives in the shared {@link #rejectNullGroup}
   * builder; message verbatim.
   *
   * Note [B4 Under-Lock Group Endpoints]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The three transitions above funnel through the unsynchronized cores
   * below. Every production caller ({@link TVar#claimGroupedWatch}, {@link
   * StmTxn#clearWatchesOnWake}) already holds {@link RtsLock#LOCK} across
   * the call, so the reentrant monitor re-entry paid per watch per
   * park/wake/cancel is dead: the under-lock endpoints run the identical
   * transition with the identical guard while the caller holds the
   * linearization guard. The state stays plain and guarded solely by {@code
   * RtsLock}; no new lock, no new JMM mode, no changed outcome (INV-RTS-004).
   * Generality is call-shape only (any grouped retry park on any workload) —
   * no workload identity anywhere on this path (INV-QUAL-006). Callers MUST
   * hold {@link RtsLock#LOCK}; stray callers keep the synchronized shells.
   * See Note [B4 Under-Lock Watch Registration] in TVar for the registration half.
   */

  /**
   * B4: {@link #tryClaimWake} core for callers already holding {@link
   * RtsLock#LOCK}. Same transition, same guard, no monitor re-entry.
   */
  boolean tryClaimWakeUnderLock() {
    if (state != State.OPEN) {
      return false;
    }
    state = State.WAKE_CLAIMED;
    return true;
  }

  /**
   * B4: {@link #tryCancel} core for callers already holding {@link
   * RtsLock#LOCK}. Same transition, same guard, no monitor re-entry.
   */
  boolean tryCancelUnderLock() {
    if (state != State.OPEN) {
      return false;
    }
    state = State.CANCELLED;
    return true;
  }

  /**
   * B4: {@link #isCancelled} core for callers already holding {@link
   * RtsLock#LOCK}. Same read, no monitor re-entry. The verdict is exact:
   * every claim/cancel transition needs {@code RtsLock}, so the group state
   * is frozen while the caller's section holds it.
   */
  boolean isCancelledUnderLock() {
    return state == State.CANCELLED;
  }
}
