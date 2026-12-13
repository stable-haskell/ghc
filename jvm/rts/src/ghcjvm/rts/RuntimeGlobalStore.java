// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Program-wide single-winner global slots: the RTS event-manager and timer threads,
 * plus the GHC.Conc.Signal handler-table store (Goal 0028 signal CAF), plus the two
 * IO-manager-thread slots below (distinct native keys from the event-manager slots).
 *
 * <p>Also the four libHSghc slots (FastString table and the three
 * {@code GHC.Utils.GlobalVars} booleans), {@code LibHSghc*} keys in the same
 * pinned {@code Globals.c} enum, reached through {@link HsVarsStore}.
 *
 * <p>Mirrors the pinned native semantics of {@code rts/Globals.c} (rev {@code 2c2ebfa8},
 * lines 75-102): {@code getOrSet} installs the FIRST NONZERO pointer, returns the WINNER
 * identity to every caller, and does NOT free losers; {@code exitGlobalStore} (lines 61-72)
 * frees the stored winners at program teardown. The FFI legs reach this store through
 * {@code unsafe ccall Ptr -> IO Ptr} ({@code Thread.hs:259}); the Haskell side follows the
 * {@code sharedCAF} protocol ({@code Conc/Sync.hs:918-927}): create a {@code StablePtr},
 * compare the returned pointer, free the loser, deref the winner.
 *
 * <p>Scope is PROGRAM/RUNTIME-wide: {@link StableTable} documents ONE PROGRAM PER JVM, and
 * the winner STAYS registered in {@link StableTable#RUNTIME} (its {@code livePtrs} are
 * already traced by the weak snapshot/trace path), so there is deliberately NO second root
 * system here. Teardown is explicit and program-level-quiescent via {@link #closeQuiescent};
 * this store is never closed on Scheduler shutdown and wires no callers.
 */
public final class RuntimeGlobalStore {
  private static final RuntimeGlobalStore EVENT = new RuntimeGlobalStore();
  private static final RuntimeGlobalStore TIMER = new RuntimeGlobalStore();
  private static final RuntimeGlobalStore SIGNAL = new RuntimeGlobalStore();
  private static final RuntimeGlobalStore EVENT_IO = new RuntimeGlobalStore();
  private static final RuntimeGlobalStore TIMER_IO = new RuntimeGlobalStore();
  private static final RuntimeGlobalStore FAST_STRING_TABLE = new RuntimeGlobalStore();
  private static final RuntimeGlobalStore GLOBAL_HAS_PPR_DEBUG = new RuntimeGlobalStore();
  private static final RuntimeGlobalStore GLOBAL_HAS_NO_DEBUG_OUTPUT = new RuntimeGlobalStore();
  private static final RuntimeGlobalStore GLOBAL_HAS_NO_STATE_HACK = new RuntimeGlobalStore();

  /** The system event-manager thread slot. */
  public static RuntimeGlobalStore systemEventThread() {
    return EVENT;
  }

  /** The system timer thread slot. */
  public static RuntimeGlobalStore systemTimerThread() {
    return TIMER;
  }

  /**
   * The GHC.Conc.Signal handler-table slot (third first-winner slot).
   *
   * <p>This is the {@code StablePtr} first-winner slot behind the {@code
   * getOrSetGHCConcSignalSignalHandlerStore} FFI leg: it is NOT the
   * integer-SPI {@link SignalHandlerStore} (the signo-to-SPI table), which
   * stores plain ints and never takes part in sharedCAF.
   */
  public static RuntimeGlobalStore systemSignalHandlerStore() {
    return SIGNAL;
  }

  /**
   * The system event IO-manager-thread slot (FROZEN seam name).
   *
   * <p>Distinct from {@link #systemEventThread}: the native side keeps
   * separate keys for the event-manager store and the IO-manager-thread
   * store. Same first-winner mechanism; the {@code IOManagerThreadStore}
   * facade (separate file) owns the leg-level protocol.
   */
  public static RuntimeGlobalStore systemEventIOManagerThread() {
    return EVENT_IO;
  }

  /**
   * The system timer IO-manager-thread slot (FROZEN seam name).
   *
   * <p>Distinct from {@link #systemTimerThread}: same split as {@link
   * #systemEventIOManagerThread}. Same first-winner mechanism.
   */
  public static RuntimeGlobalStore systemTimerIOManagerThread() {
    return TIMER_IO;
  }

  /** The libHSghc FastString-table slot ({@code LibHSghcFastStringTable} key). */
  public static RuntimeGlobalStore libHSghcFastStringTable() {
    return FAST_STRING_TABLE;
  }

  /** The {@code v_unsafeHasPprDebug} slot ({@code LibHSghcGlobalHasPprDebug} key). */
  public static RuntimeGlobalStore libHSghcGlobalHasPprDebug() {
    return GLOBAL_HAS_PPR_DEBUG;
  }

  /** The {@code v_unsafeHasNoDebugOutput} slot ({@code LibHSghcGlobalHasNoDebugOutput} key). */
  public static RuntimeGlobalStore libHSghcGlobalHasNoDebugOutput() {
    return GLOBAL_HAS_NO_DEBUG_OUTPUT;
  }

  /** The {@code v_unsafeHasNoStateHack} slot ({@code LibHSghcGlobalHasNoStateHack} key). */
  public static RuntimeGlobalStore libHSghcGlobalHasNoStateHack() {
    return GLOBAL_HAS_NO_STATE_HACK;
  }

  private StableTable.StablePtr winner;

  private RuntimeGlobalStore() {}

  /**
   * Returns the stored winner, installing {@code candidate} when the slot is empty.
   *
   * <p>A {@code null} candidate is a pure GET: it never clears the slot and returns the
   * winner, or {@code null} when empty. A non-null candidate must still be registered in
   * {@link StableTable#RUNTIME} (stale/freed and foreign-table carriers are refused loudly);
   * the first such candidate wins and every later SET loses, with the slot keeping the
   * winner. Losers are NEVER freed by this store: the caller owns the sharedCAF-side
   * loser-free, exactly as in native code.
   *
   * @return the winner identity (the installed candidate, or the earlier winner)
   * @throws IllegalStateException with a {@code REFUSED} message when a non-null candidate
   *     is not the still-registered carrier in {@link StableTable#RUNTIME}
   *
   * <p>B3 cold outlining: refusal renders live below so the fast get-or-set
   * path carries zero string concatenation. Byte-identical messages.
   */
  public synchronized StableTable.StablePtr getOrSet(StableTable.StablePtr candidate) {
    if (candidate == null) {
      return winner;
    }
    if (!StableTable.RUNTIME.contains(candidate)) {
      throw failStaleCandidate(candidate.id);
    }
    if (winner == null) {
      winner = candidate;
    }
    return winner;
  }

  private static IllegalStateException failStaleCandidate(long id) {
    return new IllegalStateException(
        "REFUSED: RuntimeGlobalStore candidate not registered in StableTable.RUNTIME id=" + id);
  }

  private static IllegalStateException failWinnerLost(long id) {
    return new IllegalStateException(
        "REFUSED: RuntimeGlobalStore winner lost out-of-band id=" + id);
  }

  /**
   * Program-level quiescent teardown: frees the stored winner (when any) from
   * {@link StableTable#RUNTIME} and clears the slot, mirroring native
   * {@code exitGlobalStore}. Empty is a no-op (idempotent); a later SET after a close wins
   * anew. A winner lost out-of-band (no longer registered) is refused loudly and the slot is
   * left unchanged.
   *
   * @throws IllegalStateException when the occupied slot's winner is no longer registered
   */
  public synchronized void closeQuiescent() {
    if (winner == null) {
      return;
    }
    if (!StableTable.RUNTIME.contains(winner)) {
      throw failWinnerLost(winner.id);
    }
    StableTable.RUNTIME.free(winner.id);
    winner = null;
  }
}
