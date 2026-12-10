// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.management.ManagementFactory;
import java.lang.management.ThreadMXBean;
import java.time.Duration;
import java.util.Optional;

/**
 * Process CPU-time leg for {@code System.CPUTime.getCPUTime} (pinned GHC:
 * picoseconds of process CPU time, user + system, since process start;
 * the value is only meaningful through differences).
 *
 * <p>Primary source is {@link ProcessHandle.Info#totalCpuDuration()}
 * (pure JDK, process-wide CPU time). Where the platform cannot supply
 * it, the current thread's CPU time ({@link ThreadMXBean}) is the
 * fallback; where neither exists the leg answers {@code -1} (fail
 * closed) instead of fabricating a timestamp from the monotonic
 * wall clock. Answers are clamped to be non-decreasing within the
 * process, mirroring {@code CLOCK_PROCESS_CPUTIME_ID} readings.
 */
public final class CpuTimeOps {
  private CpuTimeOps() {}

  private static long lastNanos = -1L;

  /** Process CPU time in nanoseconds, or {@code -1} when unavailable. */
  public static synchronized long cpuTimeNanos() {
    long v = -1L;
    try {
      Optional<Duration> d = ProcessHandle.current().info().totalCpuDuration();
      if (d.isPresent()) {
        v = d.get().toNanos();
      }
    } catch (RuntimeException e) {
      v = -1L;
    }
    if (v < 0L) {
      try {
        ThreadMXBean mx = ManagementFactory.getThreadMXBean();
        if (mx.isCurrentThreadCpuTimeSupported()) {
          v = mx.getCurrentThreadCpuTime();
        }
      } catch (RuntimeException e) {
        v = -1L;
      }
    }
    if (v < 0L) {
      return -1L;
    }
    if (v > lastNanos) {
      lastNanos = v;
    }
    return lastNanos;
  }

  /** Process CPU time in picoseconds (the {@code getCPUTime} unit). */
  public static long cpuTimePicos() {
    long ns = cpuTimeNanos();
    return ns < 0L ? -1L : ns * 1000L;
  }
}
