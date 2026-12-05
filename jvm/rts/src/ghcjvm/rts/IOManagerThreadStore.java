// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * FFI legs for the pinned RTS IO-manager-thread global stores (Goal 0028 sharedCAF):
 * {@code getOrSetSystemEventThreadIOManagerThreadStore}, {@code
 * getOrSetSystemTimerThreadIOManagerThreadStore} (both ccall unsafe/static/is_function
 * true, {@code [addr, canonical VOID] -> [addr]}; that FFI shape is reference only —
 * this slice touches neither Admission, Codegen, nor Loader). Translates FFI carriers
 * to {@link RuntimeGlobalStore} first-winner mechanics through the two FROZEN slots
 * {@link RuntimeGlobalStore#systemEventIOManagerThread} and {@link
 * RuntimeGlobalStore#systemTimerIOManagerThread}, which use DISTINCT native keys from
 * the event-manager slots behind {@link EventManagerStore}.
 *
 * <p>Exact semantic mirror of {@link EventManagerStore} legs 49-67: Java null and
 * {@code Addr.nullAddr()} (PURE token 0) are the zero-carrier (pure GET, never clears);
 * {@code StablePtr} carriers are set-candidates (registered-carrier validation inside
 * the store: stale/freed and foreign-table carriers refuse loudly without mutating
 * state); every other carrier (nonzero/static/native Addr, arbitrary objects) refuses
 * loudly. A null winner returns as {@code Addr.nullAddr()}, symmetric with the GET
 * encoding; sharedCAF compares with carrier-aware eqAddr# and derefs the winner.
 *
 * <p>Losers are NEVER freed here: the Haskell sharedCAF side owns the loser-free
 * (Conc/Sync.hs:918-927), exactly as in native code. The winner stays registered in
 * {@link StableTable#RUNTIME} and is the semantic refroot via the weak
 * snapshot/trace path ({@code WeakTrace} traces {@code StablePtr} referents
 * strongly); {@code StablePtr.edge} is administrative (ADMIN_ONLY) and there is
 * deliberately NO new root registry here. Scope is program/RUNTIME-wide (one program
 * per JVM) and survives scheduler shutdown; teardown is explicit and
 * program-level-quiescent via {@link RuntimeGlobalStore#closeQuiescent}. The existing
 * production global-store teardown stays UNWIRED (no callers wired; stated honestly,
 * not wired by this slice). No inert setters, no native RTS loading, no bound-thread
 * flag.
 *
 * <p>Native private-protocol oracle notes (comments only; the JVM never loads a
 * native RTS): pinned native semantics are {@code rts/Globals.c} rev {@code 2c2ebfa8}
 * lines 75-102 — {@code getOrSet} installs the FIRST NONZERO pointer, returns the
 * WINNER identity to every caller, does NOT free losers; {@code exitGlobalStore}
 * (lines 61-72) frees the stored winners at program teardown. Oracle verdicts for
 * these two legs (zero GET, first-winner identity, loser-kept, refusal
 * no-mutation, quiescent close frees only the winner) are asserted by {@code
 * IOManagerThreadStoreCheck} against this JVM implementation, never against a loaded
 * native RTS.
 */
public final class IOManagerThreadStore {
  private IOManagerThreadStore() {}

  /** The system event IO-manager-thread global (Globals.c IO-manager-thread store). */
  public static Object getOrSetSystemEventThreadIOManagerThreadStore(Object carrier) {
    return getOrSet(RuntimeGlobalStore.systemEventIOManagerThread(), carrier,
        "getOrSetSystemEventThreadIOManagerThreadStore");
  }

  /** The system timer IO-manager-thread global (Globals.c IO-manager-thread store). */
  public static Object getOrSetSystemTimerThreadIOManagerThreadStore(Object carrier) {
    return getOrSet(RuntimeGlobalStore.systemTimerIOManagerThread(), carrier,
        "getOrSetSystemTimerThreadIOManagerThreadStore");
  }

  private static Object getOrSet(RuntimeGlobalStore store, Object carrier, String what) {
    // B3 event-IO hot-path cold outlining: refusal construction rides cold
    // helpers so this entry carries zero string concatenation.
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

  /** B3 event-IO hot-path cold outlining: cold non-Addr refusal constructor. */
  private static IllegalStateException refuseNonStableAddr(String what, Addr a) {
    return new IllegalStateException(
        "REFUSED: " + what + " non-stable carrier " + a.profile() + "/" + a.token);
  }

  /** B3 event-IO hot-path cold outlining: cold non-StablePtr refusal constructor. */
  private static IllegalStateException refuseNonStablePtr(String what, Object carrier) {
    return new IllegalStateException("REFUSED: " + what + " non-StablePtr carrier "
        + carrier.getClass().getName());
  }
}
