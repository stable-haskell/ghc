// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.Arena;
import java.lang.foreign.FunctionDescriptor;
import java.lang.foreign.Linker;
import java.lang.foreign.MemorySegment;
import java.lang.foreign.SymbolLookup;
import java.lang.foreign.ValueLayout;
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
 *   <li>Write-poll of fd 1/2 and read-poll of fd 0 both run a real native
 *       {@code poll(2)} probe (zero timeout, once per wait slice) waiting
 *       up to {@code msecs} ({@code msecs < 0} waits until ready; w284: a
 *       full pipe now answers 0 at {@code msecs == 0} like C instead of a
 *       blind ready). A closed pipe at EOF arrives as
 *       {@code POLLIN|POLLHUP} and is ready at once — even for an infinite
 *       wait, which previously never returned there — while a
 *       {@code POLLHUP}-only or {@code POLLNVAL}-only shape (the
 *       {@code /dev/null} shapes) carries no data/error bit and stays
 *       not-ready, matching the {@code FdWaitOps} c-literal classification.
 *       The probe binds through the frozen {@link PosixLibcLookup}
 *       candidates only; with no native leg the poll refuses loudly
 *       instead of guessing from {@code available()} (w284).</li>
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
 *
 * <p>Readiness hardening (w287-p01): every {@code revents} predicate fails
 * closed on a negative word. The native probe uses {@code -1} as its
 * timeout/error sentinel, whose bits are all set, so an unguarded mask
 * test would report a miss as ready; predicates normalize through {@link
 * #maskedRevents} instead. Priority data ({@code POLLPRI}) is read
 * readiness, exactly as in C. A negative scalar fd is not a {@code pollfd}
 * array entry to ignore: this row fails closed with {@code -1}/{@code
 * EBADF}. A finite or infinite wait checks the interrupt flag before its
 * first probe and surfaces {@code EINTR} (flag kept) instead of answering
 * ready; the zero-timeout probe still polls exactly once.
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
   * Normalize a {@code revents} word for the predicates below (w287-p01):
   * a negative word (the probe's {@code -1} timeout/error sentinel, or any
   * sign-extended/foreign shape) carries no readiness and normalizes to
   * {@code 0}; a non-negative word keeps only the low 16 poll bits, so
   * stray high bits can never manufacture readiness. Failing closed here
   * means a probe miss can never be misread as a hit (every bit of
   * {@code -1} is set, so a bare mask test would say ready).
   */
  static int maskedRevents(int revents) {
    return revents < 0 ? 0 : revents & 0xFFFF;
  }

  /**
   * Readiness mask for {@code poll} revents: a read is ready on data
   * ({@code POLLIN}, or priority data {@code POLLPRI} as in C) or error,
   * and on hangup (pipe EOF arrives as {@code POLLIN|POLLHUP}, and
   * {@code POLLHUP}-only reads must wake a waiter so it observes EOF
   * instead of parking forever); a write is ready on writable, error, or
   * hangup. {@code POLLNVAL} alone is never readiness.
   */
  public static int pollReadyMask(boolean write) {
    return write ? (POLLOUT | POLLHUP | POLLERR) : (POLLIN | POLLPRI | POLLHUP | POLLERR);
  }

  /** Whether {@code revents} signals readiness in the given direction. */
  public static boolean pollIsReady(int revents, boolean write) {
    return (maskedRevents(revents) & pollReadyMask(write)) != 0;
  }

  /**
   * Read readiness for the fd-0 native probe: a data bit ({@code POLLIN}
   * or priority data {@code POLLPRI}) or an error bit ({@code POLLERR}).
   * Pipe EOF pairs {@code POLLIN} with {@code POLLHUP} and is ready;
   * {@code POLLHUP}-only (e.g. {@code /dev/null}) and {@code POLLNVAL}-only
   * shapes are not data readiness.
   */
  public static boolean pollReadReady(int revents) {
    return (maskedRevents(revents) & (POLLIN | POLLPRI | POLLERR)) != 0;
  }

  /** Whether {@code revents} carries a hangup bit. */
  public static boolean pollIsHangup(int revents) {
    return (maskedRevents(revents) & POLLHUP) != 0;
  }

  /** Pipe-EOF edge: {@code POLLIN|POLLHUP} (readable and peer closed). */
  public static boolean pollIsPipeEof(int revents) {
    int masked = maskedRevents(revents);
    return (masked & POLLIN) != 0 && (masked & POLLHUP) != 0;
  }

  /** Whether a kevent {@code flags} word carries EV_EOF. */
  public static boolean keventIsEof(short flags) {
    return ((flags & 0xFFFF) & EV_EOF) != 0;
  }

  /**
   * Whether a delivered kevent is readiness: any delivered event is
   * ready by construction, and {@code EV_EOF} (read EOF / write hangup)
   * and {@code EV_ERROR} must also wake waiters rather than be dropped.
   * The flags word is masked to its 16 defined bits first, so sign
   * extension of the {@code short} can never invent a flag.
   */
  public static boolean keventIsReady(int filter, short flags) {
    return filter == EVFILT_READ || filter == EVFILT_WRITE
        || ((flags & 0xFFFF) & (EV_EOF | EV_ERROR)) != 0;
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

  /**
   * @param fd file descriptor; only 0, 1 and 2 are this row
   * @param write nonzero to poll for writing, zero to poll for reading
   * @param msecs wait budget; 0 polls once, negative waits until ready
   *     (a closed-pipe EOF stdin is ready at once)
   * @param isSock ignored (the POSIX C branch ignores it too)
   * @return 1 ready, 0 not ready, -1 with EINTR when interrupted, or -1
   *     with EBADF for a negative fd (w287-p01 fail-closed; the {@code -1}
   *     ignore-entry rule of a {@code pollfd} array does not apply to this
   *     scalar row). errno is preserved on 1 and 0, matching C. (C instead
   *     retries poll on EINTR and never surfaces it; v3 surfaces the host
   *     interrupt. See the allowlist row.)
   */
  public static long ready(long fd, long write, long msecs, long isSock) {
    // B3 I/O hot-path cold outlining: refusal construction rides cold
    // helpers so this entry carries zero string concatenation.
    // B3 Posix-IO (See Note [B3 Posix IO Inline Budget] in {@link PosixFdOps}).
    if (fd < 0L) {
      // w287-p01: a negative scalar fd fails closed with EBADF (same shape
      // as a recorded-closed stdio fd in FdReadySafe), never a false ready
      // or timeout and never a guessed probe of a foreign descriptor.
      DeviceErrno.set(DeviceErrno.EBADF);
      return -1L;
    }
    if (fd != 0L && fd != 1L && fd != 2L) {
      throw refusePollFd(fd);
    }
    if (write != 0L) {
      if (fd == 0L) {
        throw fault(POLL_WRITE_FD0);
      }
      return waitReady(fd, (short) POLLOUT, true, clampPollMillis(msecs));
    }
    if (fd != 0L) {
      throw refusePollRead(fd);
    }
    return waitReady(fd, (short) POLLIN, false, clampPollMillis(msecs));
  }

  /**
   * Shared bounded wait over zero-timeout native probe slices (w284: both
   * directions probe the kernel; no {@code available()} guessing). A
   * probe miss (timeout/error shape, {@code revents == -1}) is not-ready,
   * never a false ready; readiness uses the read mask
   * ({@code POLLIN|POLLPRI|POLLERR}) or the write mask
   * ({@code POLLOUT|POLLHUP|POLLERR}) respectively. Errno is preserved on
   * 1/0; an interrupt answers -1 with {@code EINTR}, flag kept.
   */
  private static long waitReady(long fd, short events, boolean write, long budget) {
    // w287-p01: a bounded wait surfaces a pending interrupt as EINTR
    // before its first probe, matching C poll interrupted before any
    // readiness is observed; the flag is read, never cleared. The
    // zero-timeout shape is exempt: it is a single non-blocking probe, so
    // it still polls exactly once (below) whatever the flag holds.
    if (budget != 0L && Thread.currentThread().isInterrupted()) {
      DeviceErrno.set(DeviceErrno.EINTR);
      return -1L;
    }
    if (POLL_PROBE == null) {
      throw refuseNoProbe();
    }
    long deadline = budget > 0L ? deadlineAfter(budget) : 0L;
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment set = arena.allocate(8L);
      set.set(ValueLayout.JAVA_INT, 0L, (int) fd);
      set.set(ValueLayout.JAVA_SHORT, 4L, events);
      for (;;) {
        int revents = pollProbeRevents(set);
        // POLLNVAL-only (the Darwin /dev/null shape) is not readiness and
        // not an error on this row: the wait runs to its deadline.
        if (revents >= 0 && (write ? pollIsReady(revents, true) : pollReadReady(revents))) {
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
  }

  /**
   * One zero-timeout native {@code poll(2)} probe of the prepared set.
   * Returns the {@code revents} word when the call reports a hit, {@code
   * -1} on timeout/error/throwable; never consumes input and sets no
   * errno (-1 shapes are indistinguishable from not-ready here, never a
   * false ready).
   */
  private static int pollProbeRevents(MemorySegment set) {
    try {
      set.set(ValueLayout.JAVA_SHORT, 6L, (short) 0);
      int rc = (int) POLL_PROBE.invokeExact(set, 1, 0);
      return rc > 0 ? set.get(ValueLayout.JAVA_SHORT, 6L) & 0xFFFF : -1;
    } catch (Throwable t) {
      if (t instanceof InterruptedException) {
        Thread.currentThread().interrupt();
      }
      return -1;
    }
  }

  /**
   * Frozen-candidate libc {@code poll} downcall for the probe, or null
   * when no candidate provides it (w284: explicit absolute paths via
   * {@link PosixLibcLookup} only — never the loader-search default).
   */
  @SuppressWarnings("restricted")
  private static java.lang.invoke.MethodHandle pollProbeHandle() {
    FunctionDescriptor desc = FunctionDescriptor.of(
        ValueLayout.JAVA_INT,
        ValueLayout.ADDRESS,
        ValueLayout.JAVA_INT,
        ValueLayout.JAVA_INT);
    for (String candidate : PosixLibcLookup.candidates()) {
      try {
        SymbolLookup lookup = SymbolLookup.libraryLookup(candidate, Arena.global());
        var sym = lookup.find("poll");
        if (sym.isPresent()) {
          return Linker.nativeLinker().downcallHandle(sym.get(), desc);
        }
      } catch (RuntimeException | LinkageError e) {
        // Next frozen candidate; the caller refuses loudly if none bind.
      }
    }
    return null;
  }

  private static final java.lang.invoke.MethodHandle POLL_PROBE = pollProbeHandle();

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
   * Callers pass a {@link #clampPollMillis} budget (at most {@link
   * #MAX_POLL_MILLIS}, product cannot overflow), but saturation is
   * unconditional (w307): the millisecond-to-nanosecond product uses
   * {@link Math#multiplyExact} and a positive overflow saturates at
   * {@code Long.MAX_VALUE} instead of wrapping to a short/negative
   * wait, and the addition saturates the same way. Positive-addition
   * wraparound is detected by sign (adding a positive wait can only
   * overflow upward), so any {@code nanoTime} origin, including a
   * negative one, stays exact. Package-private for the w188/w307 triad
   * probes.
   */
  static long pollDeadlineNanos(long clampedMillis, long nowNanos) {
    long wait;
    if (clampedMillis > 0L) {
      try {
        wait = Math.multiplyExact(clampedMillis, NANOS_PER_MILLI);
      } catch (ArithmeticException overflow) {
        return Long.MAX_VALUE;
      }
    } else {
      wait = clampedMillis * NANOS_PER_MILLI;
    }
    long deadline = nowNanos + wait;
    if (wait > 0L && deadline < nowNanos) {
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

  /** w284 cold refusal: no frozen-candidate poll leg bound. */
  private static IllegalStateException refuseNoProbe() {
    return fault("fdReady native poll probe unavailable (no frozen libc candidate bound)");
  }

  /** B3 I/O hot-path cold outlining: cold read-direction refusal constructor. */
  private static IllegalStateException refusePollRead(long fd) {
    return fault("fdReady read-poll of fd " + fd + " is not this row");
  }
}
