// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Managed sharedCAF protocol for the GHC.Conc.Signal handler-table slot (Goal 0028 signal CAF).
 *
 * <p>This is the executable mirror of the Haskell {@code sharedCAF} protocol ({@code
 * Conc/Sync.hs:918-927}, cited by {@link RuntimeGlobalStore}): create a {@code StablePtr},
 * resolve it through the first-winner slot, free the loser, deref the winner. Haskell performs
 * those steps through FFI rows (the {@code getOrSetGHCConcSignalSignalHandlerStore} leg, the
 * {@code hs_free_stable_ptr} loser-free row, and {@code deRefStablePtr}); this helper performs
 * the identical steps on the managed side so the winner/loser behavior is implemented once and
 * proved by {@code SignalSharedCafCheck} without running Haskell or delivering signals.
 *
 * <p>First-winner semantics, exactly as for the event/timer slots: the slot itself NEVER frees
 * losers ({@link RuntimeGlobalStore#getOrSet}); the loser-free here is the caller's share of the
 * protocol. The winner stays registered in {@link StableTable#RUNTIME} (rooted via {@code
 * livePtrs}) until program-level quiescence, when the slot owner runs {@link
 * RuntimeGlobalStore#closeQuiescent}. There is deliberately no teardown here: a second close path
 * would split ownership of the winner's lifetime.
 *
 * <p>This helper is NOT the integer-SPI {@link SignalHandlerStore} (the signo-to-SPI table of
 * plain ints). It touches only the third {@link RuntimeGlobalStore} slot and {@link
 * StableTable#RUNTIME}; it performs no native call, installs no disposition, and runs no delivery.
 * The Scheduler-owner ingress, the runHandlers-table bridge, and the Admission/Codegen row stay
 * integrator-owned and are not referenced here.
 *
 * <p>Concurrency: {@link #shared} needs no helper-level lock. Each step is atomic on its own
 * ({@code mkPtr} registers, {@code getOrSet} is slot-synchronized, the loser-free releases only
 * the caller's own losing candidate), and the sequence needs no atomicity: concurrent racers each
 * resolve to the single winner and free only their own loser, exactly as in native code.
 */
public final class SignalSharedCaf {
  private SignalSharedCaf() {}

  /**
   * First-winner shared install of {@code value} into the signal slot.
   *
   * <ol>
   *   <li>Registers {@code value} as a fresh {@code StablePtr} candidate.
   *   <li>Resolves it through the signal slot: the first candidate wins, every later SET loses
   *       and observes the winner.
   *   <li>When this call lost, frees its own candidate (the managed analog of the Haskell {@code
   *       hs_free_stable_ptr} loser-free); a losing candidate is never left registered.
   * </ol>
   *
   * @return the winner: this call's candidate on a win, the earlier winner on a loss. The winner
   *     is always still registered in {@link StableTable#RUNTIME}.
   * @throws IllegalStateException with a {@code REFUSED} message when {@code value} is null (a
   *     sharedCAF payload is a lifted value, never null)
   *
   * <p>B3 cold outlining: the null refusal render lives below so the shared
   * fast path carries zero string materialization. Byte-identical.
   */
  public static StableTable.StablePtr shared(Object value) {
    if (value == null) {
      throw failNullValue();
    }
    StableTable.StablePtr candidate = StableTable.RUNTIME.mkPtr(value);
    StableTable.StablePtr winner =
        RuntimeGlobalStore.systemSignalHandlerStore().getOrSet(candidate);
    if (winner != candidate) {
      StableTable.RUNTIME.free(candidate.id);
    }
    return winner;
  }

  /**
   * Pure GET of the signal slot winner: the installed winner, or null when the slot is empty.
   * Never installs, never clears, never frees.
   */
  public static StableTable.StablePtr current() {
    return RuntimeGlobalStore.systemSignalHandlerStore().getOrSet(null);
  }

  private static IllegalStateException failNullValue() {
    return new IllegalStateException("REFUSED: SignalSharedCaf.shared on null value");
  }
}
