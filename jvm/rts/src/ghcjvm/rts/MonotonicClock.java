// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * JVM-wide monotonic clock for the packaged-timer thread.
 *
 * <p>Contract refs (pinned, read-only): GHC {@code Clock.hsc} {@code
 * getMonotonicTimeNSec} ({@code ccall unsafe IO Word64}); RTS {@code
 * GetTime.h} {@code StgWord64 getMonotonicNSec(void)}; POSIX {@code
 * GetTime.c} ({@code clock_gettime}/{@code mach}/{@code gettimeofday}
 * backends); JDK 25 {@code System.java} {@code nanoTime} (arbitrary
 * JVM-wide origin, MAY BE NEGATIVE, 2^63 overflow note). C ABI: {@code
 * StgWord64(void)}; monotonic nanoseconds; arbitrary origin; not
 * wall-clock time.
 *
 * <p>{@code EPOCH} is sampled ONCE at class initialisation, so every
 * call site in this JVM observes one fixed origin across
 * capability/scheduler restarts. This is trusted host metadata, NOT a
 * Haskell CAF. The read is synchronous with no park and no fiber
 * interaction; the raw 64 bits are preserved on one word lane (no
 * conversion to 32 bits or milliseconds, no abs/clamp, no errno
 * interaction). Supported elapsed range is {@code < 2^63 ns} (~292
 * years); no stronger lifetime claim is made. Fatal VM errors
 * propagate; timestamps are never fabricated.
 */
public final class MonotonicClock {
  private MonotonicClock() {}

  private static final long EPOCH = System.nanoTime();

  /**
   * Elapsed nanoseconds since the JVM-wide fixed origin.
   *
   * @return {@code System.nanoTime() - EPOCH}
   */
  public static long nowNanos() {
    return elapsed(System.nanoTime(), EPOCH);
  }

  /**
   * Pure elapsed seam: {@code now - epoch} with no scaling, abs, clamp,
   * or lane narrowing. Package-private so deterministic edge vectors
   * exercise the exact production operation; the only public entry
   * remains {@link #nowNanos}.
   */
  static long elapsed(long now, long epoch) {
    return now - epoch;
  }
}
