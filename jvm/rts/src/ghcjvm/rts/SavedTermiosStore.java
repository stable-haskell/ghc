// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Program-wide saved-termios slots for the standard file descriptors.
 *
 * <p>Mirrors the pinned native semantics of {@code rts/posix/TTY.c} (rev {@code 2c2ebfa8},
 * lines 25-40): a three-slot {@code static void *saved_termios[3]}, one per fd 0..2. {@code
 * __hscore_get_saved_termios(fd)} returns the slot for an in-range fd ({@code NULL} when
 * empty) and {@code NULL} for an out-of-range fd; {@code __hscore_set_saved_termios(fd, ts)}
 * plain-overwrites an in-range slot (no free of the old pointer) and silently ignores an
 * out-of-range fd. There is deliberately no fd-range refusal: native never fails these
 * calls, and a refusal here would diverge from native behavior.
 *
 * <p>NULL crosses as {@link Addr#nullAddr()}. A stored {@code null} or {@code nullAddr()}
 * clears the slot, exactly like storing C {@code NULL}.
 *
 * <p>Retention is FOREIGN-STORAGE retention via plain static Java reachability (static
 * slot to {@link Addr} to owner segment), not semantic-root integration: no claim is made
 * that these slots participate in the Haskell semantic traversal ({@code WeakSnapshotTaker}
 * {@code rtsRoots} is still empty and {@code WeakTrace} treats {@code NativeSegment} as a
 * leaf). The existing F-STAB/semantic-traversal hold stays explicit, and registered {@code
 * StablePtr} roots remain their separate path. One deliberate divergence from C: native
 * leaks the overwritten pointer while an overwritten JVM slot releases its {@code Addr}
 * for collection. The old buffer is unreachable from the slot afterwards, so the leak is
 * unobservable except through memory growth; collection is behaviorally identical on every
 * path that can still observe the slot.
 *
 * <p>Ordering (INV-RTS-004): both legs are {@code synchronized} on this class. That lock
 * is the chosen ordering for these terminal setup/teardown legs; native uses a plain
 * array with no locking. No VarHandle, no CAS, no measured contention claim.
 *
 * <p>Errno (w287-p03): every leg here -- get, set, {@link
 * #hasSavedTermios}, {@link #clearSavedTermios} -- is infallible by
 * construction (out-of-range fds are silent no-ops, as in native),
 * so none of them touches the errno cell: a successful call
 * preserves errno exactly, and storing C {@code NULL} normalizes to
 * an empty Java slot.
 *
 * <p>Scope is PROGRAM/RUNTIME-wide: the slots are never cleared on Scheduler shutdown.
 * Teardown is explicit and program-level-quiescent via {@link #resetQuiescent}, which only
 * clears the slots. The native {@code resetTerminalSettings} restore loop (SIGTTOU block,
 * {@code tcsetattr(fd,TCSANOW,ts)} per non-NULL slot, {@code SIG_SETMASK} restore;
 * {@code TTY.c:42-64}) and the SIGTSTP save/restore handler ({@code Signals.c:602-624})
 * are a separately owed slice behind the program quiescent hook shared with {@link
 * RuntimeGlobalStore} teardown; this store performs no implicit libc calls.
 */
public final class SavedTermiosStore {
  private SavedTermiosStore() {}

  /** The three native slots, fds 0..2; a {@code null} element reads as C {@code NULL}. */
  private static final Addr[] SLOTS = new Addr[3];

  /**
   * {@code __hscore_get_saved_termios}: the stored {@link Addr} for an in-range fd, or
   * {@link Addr#nullAddr()} when the slot is empty or the fd is out of range. Never fails.
   */
  public static synchronized Addr getSavedTermios(long fd) {
    if (fd < 0 || fd >= SLOTS.length) {
      return Addr.nullAddr();
    }
    Addr stored = SLOTS[(int) fd];
    return isNull(stored) ? Addr.nullAddr() : stored;
  }

  /** True for a Java-null or C-NULL (`nullAddr()`) slot value. */
  private static boolean isNull(Addr termios) {
    return termios == null || termios == Addr.nullAddr()
        || (termios.owner == null && termios.token == 0L);
  }

  /**
   * Whether an in-range slot currently holds a saved termios.
   * Out-of-range fds answer false, exactly as {@link
   * #getSavedTermios} answers NULL there. Never fails and never
   * touches errno (w287-p03): the native legs cannot fail, so a
   * successful probe preserves the errno cell like every other
   * successful call here.
   */
  public static synchronized boolean hasSavedTermios(long fd) {
    if (fd < 0 || fd >= SLOTS.length) {
      return false;
    }
    return !isNull(SLOTS[(int) fd]);
  }

  /**
   * Clear one in-range slot. Returns true when a saved termios was
   * present and is now cleared, false when the slot was already
   * empty or the fd is out of range (silently, as in native).
   * Never fails and never touches errno.
   */
  public static synchronized boolean clearSavedTermios(long fd) {
    if (fd < 0 || fd >= SLOTS.length) {
      return false;
    }
    boolean had = !isNull(SLOTS[(int) fd]);
    SLOTS[(int) fd] = null;
    return had;
  }

  /**
   * {@code __hscore_set_saved_termios}: plain-overwrites an in-range slot (a {@code null}
   * or {@code nullAddr()} value clears it); an out-of-range fd is silently ignored, as in
   * native. Never fails.
   */
  public static synchronized void setSavedTermios(long fd, Addr termios) {
    if (fd < 0 || fd >= SLOTS.length) {
      return;
    }
    // Normalize C NULL to a Java-null slot (w287-p03): storing the
    // nullAddr() object itself would leave a non-null slot behind
    // that reads as present to any direct slot inspection.
    SLOTS[(int) fd] = isNull(termios) ? null : termios;
  }

  /**
   * Program-level-quiescent teardown: clears all three slots. Never called on Scheduler
   * shutdown; wires no callers yet (the restore loop is an explicitly owed slice).
   */
  public static synchronized void resetQuiescent() {
    SLOTS[0] = null;
    SLOTS[1] = null;
    SLOTS[2] = null;
  }
}
