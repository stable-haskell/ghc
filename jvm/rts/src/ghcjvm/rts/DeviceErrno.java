// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * ADR 0015 allowlist version 3: the per-Haskell-thread device errno cell.
 *
 * <p>{@code __hscore_get_errno} (HsBase.h: {@code return errno}) reads this
 * cell. The device shims ({@link DeviceWrite}, {@link DeviceTty},
 * {@link DevicePoll}) set it the way C sets {@code errno}: a failing call
 * records a platform errno, a successful call preserves the cell.
 *
 * <p>The cell is per Haskell thread: it lives in the running {@link Fiber}
 * (GHC {@code rts/Schedule.c} saves/restores errno across thread switches;
 * here the value is never copied out, so no save/restore is needed). The
 * dispatcher binds the running fiber on entry ({@link Dispatcher#run}) and
 * restores the previous binding on return. With no fiber bound (harness
 * probes, unbound carriers) the calling host thread's cell is used, matching
 * C {@code errno}. {@code __hscore_set_errno} is not a version-3 row.
 */
public final class DeviceErrno {
  private DeviceErrno() {}

  /** Bad file descriptor (9 on Linux and Darwin). */
  public static final int EBADF = 9;

  /** Not a terminal (25 on Linux and Darwin). */
  public static final int ENOTTY = 25;

  /** Interrupted call (4 on Linux and Darwin). */
  public static final int EINTR = 4;

  /** Broken pipe (32 on Linux and Darwin). */
  public static final int EPIPE = 32;

  /** No space left on device (28 on Linux and Darwin). */
  public static final int ENOSPC = 28;

  /** Input/output error (5 on Linux and Darwin). A pty hangup reports this natively. */
  public static final int EIO = 5;

  /** Invalid argument (22 on Linux and Darwin). */
  public static final int EINVAL = 22;

  /** No such device or address (6 on Linux and Darwin). */
  public static final int ENXIO = 6;

  /** File too large (27 on Linux and Darwin). */
  public static final int EFBIG = 27;

  /** Try again: 11 on Linux, 35 on Darwin (selected from {@code os.name}). */
  public static final int EAGAIN = eagain();

  private static int eagain() {
    return System.getProperty("os.name", "").startsWith("Mac") ? 35 : 11;
  }

  /** Disk quota exceeded: 122 on Linux, 69 on Darwin (selected from {@code os.name}). */
  public static final int EDQUOT = edquot();

  private static int edquot() {
    return System.getProperty("os.name", "").startsWith("Mac") ? 69 : 122;
  }

  /** The calling host thread's cell, used when no fiber is bound. */
  private static final ThreadLocal<Integer> HOST = ThreadLocal.withInitial(() -> Integer.valueOf(0));

  /** The fiber running on the calling carrier, or null when unbound. */
  private static final ThreadLocal<Fiber> BOUND = new ThreadLocal<>();

  /**
   * Bind {@code f} as the calling carrier's running fiber. Returns the
   * previous binding for {@link #unbindFiber}. Production scheduler entry
   * ({@link Dispatcher#run}) only.
   */
  static Fiber bindFiber(Fiber f) {
    Fiber prev = BOUND.get();
    BOUND.set(f);
    return prev;
  }

  /** Restore the binding saved by {@link #bindFiber}. Touches no Fiber field. */
  static void unbindFiber(Fiber prev) {
    if (prev == null) {
      BOUND.remove();
    } else {
      BOUND.set(prev);
    }
  }

  /**
   * The calling Haskell thread's device errno (the bound fiber's cell), or
   * the calling host thread's cell when no fiber is bound. 0 until a shim
   * sets it. Sets nothing.
   */
  public static int get() {
    Fiber f = BOUND.get();
    return f != null ? f.deviceErrno : HOST.get().intValue();
  }

  /**
   * Record a device errno for the calling Haskell thread (the bound fiber's
   * cell), or the calling host thread's cell when no fiber is bound.
   * Production shims only.
   */
  static void set(int errno) {
    Fiber f = BOUND.get();
    if (f != null) {
      f.deviceErrno = errno;
    } else {
      HOST.set(Integer.valueOf(errno));
    }
  }
}
