// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * ADR 0015 allowlist version 3: the thread-local device errno cell.
 *
 * <p>{@code __hscore_get_errno} (HsBase.h: {@code return errno}) reads this
 * cell. The device shims ({@link DeviceWrite}, {@link DeviceTty},
 * {@link DevicePoll}) set it the way C sets {@code errno}: a failing call
 * records EBADF/ENOTTY/EINTR, a successful call preserves the cell. The cell
 * is thread-local, matching C {@code errno}; per-Haskell-thread
 * save/restore across scheduler migration is future scheduler integration,
 * not this row. {@code __hscore_set_errno} is not a version-3 row.
 */
public final class DeviceErrno {
  private DeviceErrno() {}

  /** Bad file descriptor (9 on Linux and Darwin). */
  public static final int EBADF = 9;

  /** Not a terminal (25 on Linux and Darwin). */
  public static final int ENOTTY = 25;

  /** Interrupted call (4 on Linux and Darwin). */
  public static final int EINTR = 4;

  private static final ThreadLocal<Integer> CELL = ThreadLocal.withInitial(() -> Integer.valueOf(0));

  /** The calling thread's device errno. 0 until a shim sets it. Sets nothing. */
  public static int get() {
    return CELL.get().intValue();
  }

  /** Record a device errno for the calling thread. Production shims only. */
  static void set(int errno) {
    CELL.set(Integer.valueOf(errno));
  }
}
