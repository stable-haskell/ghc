// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.FileDescriptor;
import java.io.FileInputStream;
import java.io.FileOutputStream;
import java.io.IOException;
import java.nio.channels.FileChannel;
import java.util.concurrent.TimeUnit;

/**
 * ADR 0015 allowlist version 3: the ghc-internal {@code ccall unsafe}
 * {@code isatty} row ({@code int isatty(int)}).
 *
 * <p>For fd 0, 1 or 2, answers per fd. A seekable descriptor (regular file,
 * {@code /dev/null}) is never a terminal and answers 0 through a
 * side-effect-free position query on never-closed channels; terminals never
 * support {@code lseek}, so a successful query rules out a terminal on Linux
 * and Darwin alike. A non-seekable descriptor (terminal, pipe) is asked per
 * fd: POSIX {@code test -t N} runs with inherited stdio, so its answer IS
 * {@code isatty(N)} on this process's live fd N. Exit 0 answers 1 (errno
 * preserved, matching C); any other exit answers 0 with ENOTTY. There is no
 * process-wide console check: every combination of pty/pipe/file/null
 * across the three fds matches the C library cell for cell. Any other fd
 * answers 0 with EBADF (version 3 routes only stdio).
 *
 * <p>Each non-seekable query spawns one short-lived POSIX process
 * (argv-style, no shell, bounded wait): milliseconds per call. isatty is
 * asked rarely (Handle setup), and pure Java exposes no per-fd terminal
 * query -- {@code System.console()} is process-wide, and the pinned
 * profile's pure platform (no FFM, no JNI) rules out a native downcall --
 * so the query goes through the POSIX utility. Candidates {@code /bin/test},
 * {@code /usr/bin/test}, then PATH {@code test}; if none runs (unreachable
 * on POSIX), the call faults loudly rather than guess.
 */
public final class DeviceTty {
  private DeviceTty() {}

  /** Channels on the standard fds for the seekability probe. Never closed. */
  private static final FileChannel IN_CH = new FileInputStream(FileDescriptor.in).getChannel();

  private static final FileChannel OUT_CH = new FileOutputStream(FileDescriptor.out).getChannel();

  private static final FileChannel ERR_CH = new FileOutputStream(FileDescriptor.err).getChannel();

  /** Where to find POSIX {@code test(1)}: absolute paths first, then PATH. */
  private static final String[] TEST_CANDIDATES = {"/bin/test", "/usr/bin/test", "test"};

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
    if (ttyTest(fd)) {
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
   *
   * <p>A set interrupt flag is cleared around the query and restored
   * afterwards (DV3F2-1): without that, the flag would close the channel
   * and lose the fd for the whole process. The during-syscall window is
   * a target-defined boundary, as for writes.
   */
  static boolean seekable(FileChannel ch) {
    boolean wasInterrupted = Thread.interrupted();
    try {
      ch.position();
      return true;
    } catch (IOException ex) {
      return false;
    } finally {
      if (wasInterrupted) {
        Thread.currentThread().interrupt();
      }
    }
  }

  /**
   * Ask POSIX {@code test -t N} about fd N with inherited stdio: the child
   * shares this process's fds 0-2, so exit 0 means fd N is a terminal.
   * {@code test -t} reads and writes nothing. Each candidate binary is
   * tried in order; a spawn failure moves to the next.
   *
   * @return true when fd N is a terminal
   * @throws IllegalStateException when no candidate runs, the wait times
   *     out, or the calling thread is interrupted (the interrupt flag is
   *     restored first)
   */
  static boolean ttyTest(long fd) {
    String arg = Long.toString(fd);
    IOException last = null;
    for (String test : TEST_CANDIDATES) {
      Process p;
      try {
        p = new ProcessBuilder(test, "-t", arg).inheritIO().start();
      } catch (IOException ex) {
        last = ex;
        continue;
      }
      try {
        if (!p.waitFor(60L, TimeUnit.SECONDS)) {
          p.destroyForcibly();
          throw fault("test(1) timed out on fd " + fd);
        }
      } catch (InterruptedException ex) {
        Thread.currentThread().interrupt();
        p.destroyForcibly();
        throw fault("interrupted probing fd " + fd);
      }
      return p.exitValue() == 0;
    }
    throw fault("no POSIX test(1) runs: " + last);
  }

  private static IllegalStateException fault(String why) {
    return new IllegalStateException("REFUSED: " + why);
  }
}
