// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.FileDescriptor;
import java.io.FileInputStream;
import java.io.IOException;
import java.util.concurrent.locks.LockSupport;

/**
 * ADR 0015 allowlist version 3: the ghc-internal {@code ccall} {@code fdReady}
 * rows (safe and unsafe share this implementation).
 *
 * <p>C ({@code inputReady.c}, POSIX {@code poll(2)}) returns 1 ready, 0 on
 * timeout, -1 on error. This shim covers the Hello-needed cells for fd 0, 1
 * and 2; any other fd is a loud fault (C answers 1 via POLLNVAL for a closed
 * fd; pure Java cannot observe foreign fds, so v3 refuses instead of
 * guessing). {@code isSock} is ignored, matching the POSIX C branch.
 *
 * <ul>
 *   <li>Write-poll of fd 1/2 answers 1 immediately. Pipe capacity is not
 *       inspected: a full pipe answers 1 where C with {@code msecs == 0}
 *       answers 0 (documented boundary).</li>
 *   <li>Read-poll of fd 0 answers whether input bytes are available, waiting
 *       up to {@code msecs} ({@code msecs < 0} waits until ready). An
 *       EOF/closed stdin (e.g. {@code /dev/null}, where {@code available()}
 *       is 0 at end of input) answers 0 where C answers 1 (documented
 *       boundary, pinned by a marked test). {@code msecs < 0} on an EOF
 *       stdin never returns: {@code available()} stays 0 at end of input,
 *       where native answers 1 at once. Hello never waits infinitely on
 *       stdin, so v3 leaves the wait unbounded.</li>
 *   <li>Read-poll of fd 1/2 and write-poll of fd 0 are loud faults: C answers
 *       there vary by object kind and v3 refuses rather than emulates.</li>
 * </ul>
 *
 * <p>No Haskell-side suspension is involved: the call performs no park and
 * keeps no continuation (the {@code msecs} wait is a bounded host park
 * inside the call, as in C).
 */
public final class DevicePoll {
  private DevicePoll() {}

  /** Park slice for the msecs wait loop. */
  private static final long SLICE_NANOS = 1_000_000L;

  /** One stream on fd 0, for availability probes. Never closed. */
  private static final FileInputStream IN = new FileInputStream(FileDescriptor.in);

  /**
   * @param fd file descriptor; only 0, 1 and 2 are this row
   * @param write nonzero to poll for writing, zero to poll for reading
   * @param msecs wait budget; 0 polls once, negative waits until ready
   *     (never returns on EOF stdin)
   * @param isSock ignored (the POSIX C branch ignores it too)
   * @return 1 ready, 0 not ready, -1 with EINTR when interrupted. errno is
   *     preserved on 1 and 0, matching C. (C instead retries poll on EINTR
   *     and never surfaces it; v3 surfaces the host interrupt. See the
   *     allowlist row.)
   */
  public static long ready(long fd, long write, long msecs, long isSock) {
    // B3 I/O hot-path cold outlining: refusal construction rides cold
    // helpers so this entry carries zero string concatenation.
    // B3 Posix-IO (See Note [B3 Posix IO Inline Budget] in {@link PosixFdOps}).
    if (fd != 0L && fd != 1L && fd != 2L) {
      throw refusePollFd(fd);
    }
    if (write != 0L) {
      if (fd == 0L) {
        throw fault(POLL_WRITE_FD0);
      }
      return 1L;
    }
    if (fd != 0L) {
      throw refusePollRead(fd);
    }
    long deadline = msecs > 0L ? deadlineAfter(msecs) : 0L;
    for (;;) {
      int avail;
      try {
        avail = IN.available();
      } catch (IOException ex) {
        DeviceErrno.set(DeviceErrno.EBADF);
        return -1L;
      }
      if (avail > 0) {
        return 1L;
      }
      if (msecs == 0L) {
        return 0L;
      }
      if (msecs > 0L && System.currentTimeMillis() >= deadline) {
        return 0L;
      }
      // A flag-agnostic park, not a sleep: the wait ends with EINTR when
      // the host flag is set, and the flag itself is never cleared or
      // re-asserted here, so no interrupt API is touched and nothing is
      // swallowed.
      LockSupport.parkNanos(SLICE_NANOS);
      if (Thread.currentThread().isInterrupted()) {
        DeviceErrno.set(DeviceErrno.EINTR);
        return -1L;
      }
    }
  }

  // Wall-clock millis, not nanoTime: Hello waits are short bounded probes
  // and scheduling jitter is tolerated by design (answers, not latency,
  // are asserted).
  private static long deadlineAfter(long msecs) {
    long now = System.currentTimeMillis();
    if (msecs > Long.MAX_VALUE - now) {
      return Long.MAX_VALUE;
    }
    return now + msecs;
  }

  private static IllegalStateException fault(String why) {
    return new IllegalStateException("REFUSED: " + why);
  }

  /** B3 I/O hot-path cold outlining: prebuilt constant refusal, no concatenation. */
  private static final String POLL_WRITE_FD0 = "fdReady write-poll of fd 0 is not this row";

  /** B3 I/O hot-path cold outlining: cold unknown-fd refusal constructor. */
  private static IllegalStateException refusePollFd(long fd) {
    return fault("fdReady fd " + fd + " is not 0, 1 or 2");
  }

  /** B3 I/O hot-path cold outlining: cold read-direction refusal constructor. */
  private static IllegalStateException refusePollRead(long fd) {
    return fault("fdReady read-poll of fd " + fd + " is not this row");
  }
}
