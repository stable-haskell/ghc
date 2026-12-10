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
 *
 * <p>Timeout bounds (w188-04): the finite wait runs on the monotonic {@link
 * System#nanoTime} clock, never the wall clock, so a system-clock step
 * cannot shorten or extend a bounded probe. The deadline addition
 * saturates, and budgets above the C {@code poll(2)} {@code int} ceiling
 * clamp to {@link #MAX_POLL_MILLIS} instead of waiting a divergent
 * duration (real callers marshal a CInt, so larger budgets are
 * out-of-contract). Every negative budget canonicalizes to {@code -1}
 * (infinite, matching C {@code INFTIM} for any negative timeout).
 */
public final class DevicePoll {
  private DevicePoll() {}

  // poll(2) revents bits (<poll.h>, identical on Darwin/Linux).
  /** Data readable (also set at pipe EOF). */
  public static final int POLLIN = 0x01;
  /** Priority data readable. */
  public static final int POLLPRI = 0x02;
  /** Writing now possible. */
  public static final int POLLOUT = 0x04;
  /** Error condition. */
  public static final int POLLERR = 0x08;
  /** Hangup (peer closed; pipe EOF pairs with POLLIN). */
  public static final int POLLHUP = 0x10;
  /** Invalid fd in the set. */
  public static final int POLLNVAL = 0x20;

  // kevent(2) filters/flags (<sys/event.h>, BSD/Darwin).
  /** Read filter. */
  public static final int EVFILT_READ = -1;
  /** Write filter. */
  public static final int EVFILT_WRITE = -2;
  /** Add the event to the kqueue. */
  public static final int EV_ADD = 0x0001;
  /** Edge-triggered delivery. */
  public static final int EV_CLEAR = 0x0020;
  /** Error on this event. */
  public static final int EV_ERROR = 0x4000;
  /** EOF/hangup on this event. */
  public static final int EV_EOF = 0x8000;

  /**
   * Readiness mask for {@code poll} revents: a read is ready on data or
   * error, and on hangup (pipe EOF arrives as {@code POLLIN|POLLHUP}, and
   * {@code POLLHUP}-only reads must wake a waiter so it observes EOF
   * instead of parking forever); a write is ready on writable, error, or
   * hangup. {@code POLLNVAL} alone is never readiness.
   */
  public static int pollReadyMask(boolean write) {
    return write ? (POLLOUT | POLLHUP | POLLERR) : (POLLIN | POLLHUP | POLLERR);
  }

  /** Whether {@code revents} signals readiness in the given direction. */
  public static boolean pollIsReady(int revents, boolean write) {
    return (revents & pollReadyMask(write)) != 0;
  }

  /** Whether {@code revents} carries a hangup bit. */
  public static boolean pollIsHangup(int revents) {
    return (revents & POLLHUP) != 0;
  }

  /** Pipe-EOF edge: {@code POLLIN|POLLHUP} (readable and peer closed). */
  public static boolean pollIsPipeEof(int revents) {
    return (revents & POLLIN) != 0 && (revents & POLLHUP) != 0;
  }

  /** Whether a kevent {@code flags} word carries EV_EOF. */
  public static boolean keventIsEof(short flags) {
    return (flags & EV_EOF) != 0;
  }

  /**
   * Whether a delivered kevent is readiness: any delivered event is
   * ready by construction, and {@code EV_EOF} (read EOF / write hangup)
   * and {@code EV_ERROR} must also wake waiters rather than be dropped.
   */
  public static boolean keventIsReady(int filter, short flags) {
    return filter == EVFILT_READ || filter == EVFILT_WRITE
        || (flags & (EV_EOF | EV_ERROR)) != 0;
  }

  /** Park slice for the msecs wait loop. */
  private static final long SLICE_NANOS = 1_000_000L;

  /**
   * Largest finite poll budget in milliseconds: the C {@code poll(2)}
   * {@code int} ceiling. Larger budgets clamp here (w188-04); callers
   * marshal a CInt, so anything above never arrives from a real call.
   */
  static final long MAX_POLL_MILLIS = Integer.MAX_VALUE;

  /** Nanoseconds per millisecond, for deadline arithmetic. */
  private static final long NANOS_PER_MILLI = 1_000_000L;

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
    // w188-04: canonicalize first so every negative is one infinite shape
    // and every oversized finite budget is one clamped shape.
    long budget = clampPollMillis(msecs);
    long deadline = budget > 0L ? deadlineAfter(budget) : 0L;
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
      if (budget == 0L) {
        return 0L;
      }
      // Monotonic difference compare: wraparound-safe, and a saturated
      // deadline (Long.MAX_VALUE) only fires ~292 years out.
      if (budget > 0L && System.nanoTime() - deadline >= 0L) {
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

  /**
   * Canonicalize a wait budget (w188-04): every negative budget is the one
   * infinite shape ({@code -1}, matching C {@code INFTIM} for any negative
   * {@code poll} timeout); finite budgets clamp to {@link #MAX_POLL_MILLIS}.
   * Package-private for the w188 triad probe.
   */
  static long clampPollMillis(long msecs) {
    if (msecs < 0L) {
      return -1L;
    }
    return Math.min(msecs, MAX_POLL_MILLIS);
  }

  /**
   * Monotonic deadline for a canonical positive budget (w188-04): the
   * B3-budgeted hot entry (see Note [B3 Posix IO Inline Budget] in {@link
   * PosixFdOps}). Callers pass a {@link #clampPollMillis} canonical
   * budget; the saturating nanoTime addition lives in {@link
   * #pollDeadlineNanos} so probes can pin the arithmetic exactly.
   */
  private static long deadlineAfter(long clampedMillis) {
    return pollDeadlineNanos(clampedMillis, System.nanoTime());
  }

  /**
   * Saturated monotonic deadline for a canonical positive budget.
   * {@code clampedMillis} must be positive and at most {@link
   * #MAX_POLL_MILLIS}, so the millisecond-to-nanosecond product cannot
   * overflow; only the addition can, and it saturates at {@code
   * Long.MAX_VALUE}. Wraparound is detected by sign (adding a positive
   * wait can only overflow upward), so any {@code nanoTime} origin,
   * including a negative one, stays exact. Package-private for the w188
   * triad probe.
   */
  static long pollDeadlineNanos(long clampedMillis, long nowNanos) {
    long wait = clampedMillis * NANOS_PER_MILLI;
    long deadline = nowNanos + wait;
    if (deadline < nowNanos) {
      return Long.MAX_VALUE;
    }
    return deadline;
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
