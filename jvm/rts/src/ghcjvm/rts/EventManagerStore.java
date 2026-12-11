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

  /**
   * Event-manager control/wakeup file descriptors ({@code
   * setTimerManagerControlFd}, {@code setIOManagerControlFd}, {@code
   * setIOManagerWakeupFd} in {@code GHC.Internal.Event.Thread} /
   * {@code GHC.Internal.Event.Control}: each {@code foreign ccall unsafe
   * static} {@code (int32, void#) -> []}).
   *
   * <p>Native RTS parks the manager threads on these descriptors (eventfd
   * or pipe) and the setters re-point them at runtime. The JVM scheduler
   * never parks on a file descriptor, so there is no descriptor to
   * re-point: the setters record the last-set value (volatile, one cell
   * per role, so concurrent manager threads observe a coherent value)
   * and every other behavior is a no-op. The unset value is {@code -1}
   * (closed/absent, matching the pinned {@code setIOManagerWakeupFd(-1)}
   * cleanup sites in the boot {@code Event.Control} / {@code
   * Event.Manager} / {@code TimerManager} documents).
   */
  private static volatile int timerManagerControlFd = -1;
  private static volatile int ioManagerControlFd = -1;
  private static volatile int ioManagerWakeupFd = -1;

  /**
   * Record the timer-manager control descriptor ({@code
   * setTimerManagerControlFd}). Record-only: no descriptor is re-pointed
   * and no thread is woken (the JVM scheduler never parks on fds).
   *
   * @param fd the control descriptor to record ({@code -1} absent or {@code >= 0}
   *     means closed/absent)
   */
  public static void setTimerManagerControlFd(int fd) {
    checkedFd(fd, "setTimerManagerControlFd");
    timerManagerControlFd = fd;
  }

  /** The last value recorded by {@link #setTimerManagerControlFd}. */
  public static int timerManagerControlFd() {
    return timerManagerControlFd;
  }

  /**
   * Record the IO-manager control descriptor ({@code
   * setIOManagerControlFd}). Record-only, same contract as {@link
   * #setTimerManagerControlFd}.
   *
   * @param fd the control descriptor to record ({@code -1} absent or {@code >= 0}
   *     means closed/absent)
   */
  public static void setIOManagerControlFd(int fd) {
    checkedFd(fd, "setIOManagerControlFd");
    ioManagerControlFd = fd;
  }

  /** The last value recorded by {@link #setIOManagerControlFd}. */
  public static int ioManagerControlFd() {
    return ioManagerControlFd;
  }

  /**
   * Record the IO-manager wakeup descriptor ({@code setIOManagerWakeupFd}).
   * Record-only, same contract as {@link #setTimerManagerControlFd}.
   *
   * @param fd the wakeup descriptor to record ({@code -1} absent or {@code >= 0}
   *     means closed/absent)
   */
  public static void setIOManagerWakeupFd(int fd) {
    checkedFd(fd, "setIOManagerWakeupFd");
    ioManagerWakeupFd = fd;
  }

  /** The last value recorded by {@link #setIOManagerWakeupFd}. */
  public static int ioManagerWakeupFd() {
    return ioManagerWakeupFd;
  }

  /** Registration guard: {@code -1} (absent) or a real descriptor number only. */
  private static void checkedFd(int fd, String what) {
    if (fd < -1) {
      throw new IllegalStateException(
          "REFUSED: EventManagerStore." + what + " fd " + fd
              + " below the -1 absent sentinel; refusing to record");
    }
  }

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
