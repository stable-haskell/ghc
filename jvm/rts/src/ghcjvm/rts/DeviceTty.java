// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.FileDescriptor;
import java.io.FileInputStream;
import java.io.FileOutputStream;
import java.io.IOException;
import java.nio.channels.FileChannel;

/**
 * ADR 0015 allowlist version 3: the ghc-internal {@code ccall unsafe}
 * {@code isatty} row ({@code int isatty(int)}).
 *
 * <p>For fd 0, 1 or 2, answers per fd: a seekable descriptor (regular file,
 * {@code /dev/null}) is never a terminal, so it answers 0; a non-seekable
 * one (terminal, pipe) answers 1 when {@link System#console()} is non-null
 * and 0 otherwise. Any other fd answers 0. The seekability probe is a
 * side-effect-free position query: terminals never support {@code lseek},
 * so a successful query rules out a terminal on Linux and Darwin alike.
 * Mixed redirection where a terminal fd is not the console (only some of
 * fds 0-2 on a terminal) still answers 0 for a tty fd where C answers 1;
 * that is the documented version-3 boundary (Hello runs under uniform
 * redirection). The false-positive direction (1 for a redirected fd) is
 * gone: every remaining mismatch answers 0 where C answers 1.
 */
public final class DeviceTty {
  private DeviceTty() {}

  /** Channels on the standard fds for the seekability probe. Never closed. */
  private static final FileChannel IN_CH = new FileInputStream(FileDescriptor.in).getChannel();

  private static final FileChannel OUT_CH = new FileOutputStream(FileDescriptor.out).getChannel();

  private static final FileChannel ERR_CH = new FileOutputStream(FileDescriptor.err).getChannel();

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
    if (seekable(channelFor(fd))) {
      DeviceErrno.set(DeviceErrno.ENOTTY);
      return 0L;
    }
    if (System.console() != null) {
      return 1L;
    }
    DeviceErrno.set(DeviceErrno.ENOTTY);
    return 0L;
  }

  private static FileChannel channelFor(long fd) {
    if (fd == 0L) {
      return IN_CH;
    }
    return fd == 1L ? OUT_CH : ERR_CH;
  }

  /**
   * Whether the descriptor supports a position query. Terminals and pipes
   * throw ({@code ESPIPE}); regular files and {@code /dev/null} answer.
   * A position query never moves the offset.
   */
  static boolean seekable(FileChannel ch) {
    try {
      ch.position();
      return true;
    } catch (IOException ex) {
      return false;
    }
  }
}
