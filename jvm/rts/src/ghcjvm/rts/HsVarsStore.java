// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * FFI legs for the pinned libHSghc global-variable stores (Goal 0037 hsvars158):
 * {@code getOrSetLibHSghcFastStringTable} ({@code GHC.Data.FastString}, {@code Ptr a ->
 * IO (Ptr a)}), {@code getOrSetLibHSghcGlobalHasPprDebug},
 * {@code getOrSetLibHSghcGlobalHasNoDebugOutput} and
 * {@code getOrSetLibHSghcGlobalHasNoStateHack} ({@code GHC.Utils.GlobalVars}
 * {@code SHARED_GLOBAL_VAR} accessors, {@code Ptr (IORef a) -> IO (Ptr (IORef a))}).
 * All four are {@code foreign import ccall unsafe} with one addr lane in and one addr
 * lane out; the production lowering admits exactly that shape and no other.
 *
 * <p>Exact semantic mirror of {@link IOManagerThreadStore}: Java null and
 * {@code Addr.nullAddr()} (PURE token 0) are the zero-carrier (pure GET, never clears);
 * {@code StablePtr} carriers are set-candidates (registered-carrier validation inside
 * the store: stale/freed and foreign-table carriers refuse loudly without mutating
 * state); every other carrier (nonzero/static/native Addr, arbitrary objects) refuses
 * loudly. A null winner returns as {@code Addr.nullAddr()}, symmetric with the GET
 * encoding; sharedCAF compares with carrier-aware eqAddr# and derefs the winner.
 *
 * <p>Each leg uses its OWN first-winner slot in {@link RuntimeGlobalStore} (the four
 * distinct {@code LibHSghc*} keys of pinned {@code rts/Globals.c}), so the slots are
 * isolated: installing the FastString table never aliases a GlobalVars boolean.
 * Losers are NEVER freed here: the Haskell sharedCAF side owns the loser-free,
 * exactly as in native code. The winner stays registered in
 * {@link StableTable#RUNTIME} and is the semantic refroot via the weak
 * snapshot/trace path; scope is program/RUNTIME-wide (one program per JVM) and
 * teardown is explicit and program-level-quiescent via
 * {@link RuntimeGlobalStore#closeQuiescent}. No C, no FFM, no native RTS loading.
 *
 * <p>Native private-protocol oracle notes (comments only): pinned native semantics
 * are {@code rts/Globals.c} {@code getOrSetKey} — installs the FIRST NONZERO
 * pointer under a lock (double-checked), returns the WINNER identity to every
 * caller, does NOT free losers; {@code exitGlobalStore} frees the stored winners
 * at program teardown. The synchronized {@link RuntimeGlobalStore#getOrSet}
 * provides the same atomic first-winner guarantee under concurrent attempts.
 */
public final class HsVarsStore {
  private HsVarsStore() {}

  /** The shared FastString table global ({@code GHC.Data.FastString} {@code stringTable}). */
  public static Object getOrSetLibHSghcFastStringTable(Object carrier) {
    return getOrSet(RuntimeGlobalStore.libHSghcFastStringTable(), carrier,
        "getOrSetLibHSghcFastStringTable");
  }

  /** The {@code v_unsafeHasPprDebug} global ({@code GHC.Utils.GlobalVars}). */
  public static Object getOrSetLibHSghcGlobalHasPprDebug(Object carrier) {
    return getOrSet(RuntimeGlobalStore.libHSghcGlobalHasPprDebug(), carrier,
        "getOrSetLibHSghcGlobalHasPprDebug");
  }

  /** The {@code v_unsafeHasNoDebugOutput} global ({@code GHC.Utils.GlobalVars}). */
  public static Object getOrSetLibHSghcGlobalHasNoDebugOutput(Object carrier) {
    return getOrSet(RuntimeGlobalStore.libHSghcGlobalHasNoDebugOutput(), carrier,
        "getOrSetLibHSghcGlobalHasNoDebugOutput");
  }

  /** The {@code v_unsafeHasNoStateHack} global ({@code GHC.Utils.GlobalVars}). */
  public static Object getOrSetLibHSghcGlobalHasNoStateHack(Object carrier) {
    return getOrSet(RuntimeGlobalStore.libHSghcGlobalHasNoStateHack(), carrier,
        "getOrSetLibHSghcGlobalHasNoStateHack");
  }

  private static Object getOrSet(RuntimeGlobalStore store, Object carrier, String what) {
    StableTable.StablePtr candidate;
    if (carrier == null) {
      candidate = null;
    } else if (carrier instanceof Addr a) {
      if (a.profile() == Addr.Profile.PURE && a.token == 0L) {
        candidate = null;
      } else {
        throw refuseNonStableAddr(what, a);
      }
    } else if (carrier instanceof StableTable.StablePtr sp) {
      candidate = sp;
    } else {
      throw refuseNonStablePtr(what, carrier);
    }
    StableTable.StablePtr winner = store.getOrSet(candidate);
    return winner == null ? Addr.nullAddr() : winner;
  }

  private static IllegalStateException refuseNonStableAddr(String what, Addr a) {
    return new IllegalStateException(
        "REFUSED: " + what + " non-stable carrier " + a.profile() + "/" + a.token);
  }

  private static IllegalStateException refuseNonStablePtr(String what, Object carrier) {
    return new IllegalStateException("REFUSED: " + what + " non-StablePtr carrier "
        + carrier.getClass().getName());
  }
}
