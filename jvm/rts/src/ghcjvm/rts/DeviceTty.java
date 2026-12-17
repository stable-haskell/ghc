// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.FileDescriptor;
import java.io.FileInputStream;
import java.io.FileOutputStream;
import java.io.IOException;
import java.nio.channels.FileChannel;
import java.nio.file.Files;
import java.nio.file.Path;

/**
 * ADR 0015 allowlist version 3: the ghc-internal {@code ccall unsafe}
 * {@code isatty} row ({@code int isatty(int)}).
 *
 * <p>For fd 0, 1 or 2, answers per fd. A seekable descriptor (regular
 * file, {@code /dev/null}) is never a terminal and answers 0 through a
 * side-effect-free position query on never-closed channels; terminals
 * never support {@code lseek}, so a successful query rules out a
 * terminal on Linux and Darwin alike. A non-seekable descriptor
 * (terminal, pipe) is answered by heuristic, with no subprocess and no
 * PATH lookup (operator decision 2026-09-29): where
 * {@code /proc/self/fd} exists (Linux) the fd's own link target
 * decides ({@code /dev/pts/N} and {@code /dev/tty*} are terminals;
 * pipes, sockets and anything else are not), which is exact per fd;
 * everywhere else (macOS) the process-wide {@link System#console()}
 * bit decides. A 1 preserves errno, matching C; a 0 for fd 0-2 sets
 * ENOTTY. In this pure fallback any other fd answers 0 with EBADF
 * (version 3 routes only stdio; the native-profile delegation below
 * answers every fd exactly), as does a std fd whose own channel was
 * closed. An fd closed
 * out from under an open channel is target-defined: pure Java cannot
 * observe it. A std fd closed before exec is likewise target-defined
 * (DV4-1): the JVM reuses the freed descriptor (observed:
 * lib/modules), so the probe answers 0 with ENOTTY where C answers 0
 * with EBADF.
 *
 * <p>When the native profile is selected, this facade delegates to
 * the exact libc probe {@link PosixFdOps#isatty} for every fd (the
 * w304 parity fix): an open pipe or regular file answers 0 with
 * ENOTTY and a closed or never-opened fd answers 0 with EBADF, on
 * Darwin and Linux alike, instead of the pure heuristic's
 * fd&gt;2-always-EBADF and macOS console-bit guesses below. Any
 * delegation failure (unbound handle, out-of-range fd, interrupted
 * downcall) falls back to the heuristic, which is flag-agnostic.
 *
 * <p>Mixed terminal/pipe per-fd accuracy in the pure fallback is
 * TARGET-DEFINED: exact on Linux via {@code /proc}, approximate on
 * macOS via the console bit (a pty fd without a console answers 0
 * where C answers 1; a pipe fd with a console answers 1 where C
 * answers 0). Exotic terminal devices outside the link-target rule
 * are likewise target-defined in the fallback only. The
 * position query runs on the tty lane's never-interrupted worker thread
 * ({@link DeviceWorker}) while the caller waits flag-agnostically
 * (DV3F2-1, DV5-4): no flag state on the calling thread can close the
 * channel, the call touches no interrupt API, costs no thread per call,
 * and the during-syscall window of the old in-place query is gone.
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
   *     fd 0-2, EBADF on 0 for any other fd or a closed std channel.
   */
  public static long isatty(long fd) {
    // w304: exact libc parity whenever the native profile is live
    // (every fd, not just stdio). A 1 preserves the errno cell
    // exactly like C; a 0 publishes the kernel errno from the
    // capture (ENOTTY open non-terminal, EBADF bad/closed fd).
    if (PosixFdOps.isNativeProfile()) {
      int savedNativeErrno = DeviceErrno.get();
      DeviceWrite.flushStdout();
      try {
        int rc = PosixFdOps.isatty(fd);
        if (rc == 1) {
          DeviceErrno.set(savedNativeErrno);
        }
        return rc;
      } catch (RuntimeException e) {
        // Fall through to the flag-agnostic heuristic below (e.g.
        // an interrupted downcall on a flagged carrier thread);
        // the caller's interrupt flag is left exactly as found.
      }
    }
    if (fd != 0L && fd != 1L && fd != 2L) {
      DeviceErrno.set(DeviceErrno.EBADF);
      return 0L;
    }
    // W19-2: an isatty probe observes a drained stdout. A successful
    // isatty preserves errno exactly like C, so save the cell across
    // the flush (whose own failure may publish errno) and restore it
    // on the terminal path (w287-p03); every 0 path sets its errno
    // below, overwriting whatever the flush published.
    int savedErrno = DeviceErrno.get();
    DeviceWrite.flushStdout();
    FileChannel ch = channelFor(fd);
    if (!ch.isOpen()) {
      // Closed after startup through its own channel, the only way this
      // happens in the pure profile: EBADF, matching C (DV3F3-4).
      DeviceErrno.set(DeviceErrno.EBADF);
      return 0L;
    }
    if (seekable(ch)) {
      DeviceErrno.set(DeviceErrno.ENOTTY);
      return 0L;
    }
    if (procMissing(fd)) {
      // /proc exists but carries no entry for this fd: the descriptor
      // was closed underneath its still-open channel. C answers 0
      // with EBADF; the console-bit fallback would guess (w287-p03).
      DeviceErrno.set(DeviceErrno.EBADF);
      return 0L;
    }
    if (terminal(fd)) {
      DeviceErrno.set(savedErrno);
      return 1L;
    }
    DeviceErrno.set(DeviceErrno.ENOTTY);
    return 0L;
  }

  /**
   * The std channel for fd 0-2. Package-private so the {@code isatty-closed}
   * probe can close one (DV3F3-4); production never closes these channels.
   */
  static FileChannel channelFor(long fd) {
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
   * <p>The query runs on the tty lane worker (DV3F2-1, DV5-4, DV6-1): a
   * channel query on a thread with a set host flag closes the channel
   * and loses the fd for the whole process, and this call must not touch
   * the caller's flag at all. The worker's flag stays clear (no reference
   * escapes, nothing interrupts it), so its query always runs clean;
   * the caller waits parked on a per-task permit however its flag is
   * set (DV6-2: no spin), which reports nothing and leaves the flag
   * value unchanged however the wait ends. No thread is created per
   * call. The
   * channels stay shared: a position query is thread-safe and moves no
   * offset.
   */
  static boolean seekable(FileChannel ch) {
    return DeviceWorker.seekable(ch);
  }

  /**
   * Whether a non-seekable fd (terminal or pipe) is a terminal. Where
   * {@code /proc/self/fd} exists the fd's own link target decides
   * (exact per fd); otherwise the process-wide console bit decides
   * (approximate in mixed cases). No subprocess, no PATH lookup.
   */
  static boolean terminal(long fd) {
    Boolean proc = procTerminal(fd);
    if (proc != null) {
      return proc.booleanValue();
    }
    return System.console() != null;
  }

  /**
   * The {@code /proc/self/fd} answer for fd N, or null when
   * {@code /proc} is absent, unreadable or denied (the caller falls
   * back to the console bit). Never faults.
   *
   * <p>B3 Posix-IO (See Note [B3 Posix IO Inline Budget] in {@link
   * PosixFdOps}): the production fd directory ({@link #PROC_SELF_FD}) is
   * resolved once, not once per probe; tests keep injecting fake roots
   * through the two-argument overload below.
   */
  private static final Path PROC_SELF_FD = Path.of("/proc/self/fd");

  static Boolean procTerminal(long fd) {
    return procTerminal(PROC_SELF_FD, fd);
  }

  /**
   * True when {@code /proc/self/fd} exists but has no entry for fd:
   * the descriptor is gone while its Java channel may still look
   * open. False wherever {@code /proc} is absent (macOS keeps the
   * documented console-bit fallback). Never faults.
   */
  static boolean procMissing(long fd) {
    return procMissing(PROC_SELF_FD, fd);
  }

  /** The injected-root form of {@link #procMissing(long)}. Never faults. */
  static boolean procMissing(Path fdDir, long fd) {
    try {
      if (!Files.isDirectory(fdDir)) {
        return false;
      }
      return !Files.exists(fdDir.resolve(Long.toString(fd)),
          java.nio.file.LinkOption.NOFOLLOW_LINKS);
    } catch (RuntimeException ex) {
      return false;
    }
  }

  /**
   * The fd-dir answer for fd N: {@code fdDir} is
   * {@code /proc/self/fd} in production; tests inject a fake root
   * (DV3F3-2). Null when the entry is absent, unreadable or denied.
   * Never faults.
   */
  static Boolean procTerminal(Path fdDir, long fd) {
    String target;
    try {
      target = Files.readSymbolicLink(fdDir.resolve(Long.toString(fd))).toString();
    } catch (IOException | SecurityException ex) {
      return null;
    }
    return Boolean.valueOf(terminalTarget(target));
  }

  /**
   * Whether a {@code /proc/self/fd} link target is a terminal device:
   * pty slaves ({@code /dev/pts/N}) and {@code /dev/tty*} (the
   * controlling terminal, virtual consoles, serial lines) are; pipes
   * ({@code pipe:[ino]}), sockets and anything else are not. Exotic
   * terminal devices outside this rule are target-defined.
   */
  static boolean terminalTarget(String target) {
    // Total over null/empty (w287-p03): a malformed link target is
    // simply not a terminal, never an NPE out of the probe.
    if (target == null || target.isEmpty()) {
      return false;
    }
    return target.startsWith("/dev/pts/")
        || target.startsWith("/dev/tty")
        || target.startsWith("/dev/vc/")
        || target.equals("/dev/console");
  }
}
