// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * FFI legs for the pinned RTS global stores (Goal 0028 sharedCAF):
 * {@code getOrSetSystemEventThreadEventManagerStore}, {@code
 * getOrSetSystemTimerThreadEventManagerStore} (unsafe ccall Ptr -&gt;
 * IO Ptr, Thread.hs:259), and {@code
 * getOrSetGHCConcSignalSignalHandlerStore} (Goal 0028 signal CAF: the
 * GHC.Conc.Signal handler-table store, same unsafe ccall Ptr -&gt; IO
 * Ptr shape). Translates FFI carriers to {@link
 * RuntimeGlobalStore} first-winner mechanics: Java null and {@code
 * Addr.nullAddr()} (PURE token 0) are the zero-carrier (pure GET);
 * {@code StablePtr} carriers are set-candidates (registered-carrier
 * validation inside the store); every other carrier (nonzero Addr,
 * foreign objects) refuses loudly. A null winner returns as {@code
 * Addr.nullAddr()}, symmetric with the GET encoding; sharedCAF
 * compares with carrier-aware eqAddr# and derefs the winner.
 */
public final class EventManagerStore {
  private EventManagerStore() {}

  /** The system event-thread global (Globals.c event store). */
  public static Object getOrSetSystemEventThread(Object carrier) {
    return getOrSet(RuntimeGlobalStore.systemEventThread(), carrier,
        "getOrSetSystemEventThreadEventManagerStore");
  }

  /** The system timer-thread global (Globals.c timer store). */
  public static Object getOrSetSystemTimerThread(Object carrier) {
    return getOrSet(RuntimeGlobalStore.systemTimerThread(), carrier,
        "getOrSetSystemTimerThreadEventManagerStore");
  }

  /**
   * The GHC.Conc.Signal handler-table global (Goal 0028 signal CAF).
   *
   * <p>Same carrier contract as the event/timer legs: Java null and {@code
   * Addr.nullAddr()} GET, {@code StablePtr} carriers SET through the third
   * first-winner slot, every other carrier refuses loudly. This serves the
   * {@code getOrSetGHCConcSignalSignalHandlerStore} row; the integer-SPI
   * {@code SignalHandlerStore} is a different table and is NOT this store.
   */
  public static Object getOrSetGHCConcSignalSignalHandlerStore(Object carrier) {
    return getOrSet(RuntimeGlobalStore.systemSignalHandlerStore(), carrier,
        "getOrSetGHCConcSignalSignalHandlerStore");
  }

  private static Object getOrSet(RuntimeGlobalStore store, Object carrier, String what) {
    StableTable.StablePtr candidate;
    if (carrier == null) {
      candidate = null;
    } else if (carrier instanceof Addr a) {
      if (a.profile() == Addr.Profile.PURE && a.token == 0L) {
        candidate = null;
      } else {
        throw new IllegalStateException(
            "REFUSED: " + what + " non-stable carrier " + a.profile() + "/" + a.token);
      }
    } else if (carrier instanceof StableTable.StablePtr sp) {
      candidate = sp;
    } else {
      throw new IllegalStateException("REFUSED: " + what + " non-StablePtr carrier "
          + carrier.getClass().getName());
    }
    StableTable.StablePtr winner = store.getOrSet(candidate);
    return winner == null ? Addr.nullAddr() : winner;
  }
}
