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
    return stored == null ? Addr.nullAddr() : stored;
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
    SLOTS[(int) fd] = termios;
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
