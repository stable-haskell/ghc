// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * ADR 0015 allowlist version 3: the ghc-internal {@code ccall unsafe}
 * {@code isatty} row ({@code int isatty(int)}).
 *
 * <p>For fd 0, 1 or 2, answers 1 when {@link System#console()} is non-null
 * (the standard fds are on a terminal) and 0 otherwise. Any other fd answers
 * 0. Pure Java has no per-fd tty query, so mixed redirection (only some of
 * fds 0-2 on a terminal) answers 0 for a tty fd where C answers 1; that is
 * the documented version-3 boundary (Hello runs under uniform redirection).
 */
public final class DeviceTty {
  private DeviceTty() {}

  /**
   * @param fd file descriptor
   * @return 1 on a terminal, else 0. errno: preserved on 1, ENOTTY on 0 for
   *     fd 0-2, EBADF on 0 for any other fd.
   */
  public static long isatty(long fd) {
    if (fd != 0L && fd != 1L && fd != 2L) {
      DeviceErrno.set(DeviceErrno.EBADF);
      return 0L;
    }
    if (System.console() != null) {
      return 1L;
    }
    DeviceErrno.set(DeviceErrno.ENOTTY);
    return 0L;
  }
}
