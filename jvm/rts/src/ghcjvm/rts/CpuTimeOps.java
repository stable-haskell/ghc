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
 * it, the sum of every thread's CPU time ({@link ThreadMXBean}) is
 * the fallback — also process-wide. (An earlier revision fell back
 * to the <em>current thread's</em> CPU time, which silently changed
 * the measured quantity with the calling Java thread: scheduler
 * thread switches between a start/end pair then inflated or
 * inverted {@code getCPUTime} differences, the CPUTime001 shape.)
 * Where neither source exists the leg answers {@code -1} (fail
 * closed) instead of fabricating a timestamp from the monotonic
 * wall clock. Answers are clamped to be non-decreasing within the
 * process, mirroring {@code CLOCK_PROCESS_CPUTIME_ID} readings.
 * Picosecond conversion saturates at {@code Long.MAX_VALUE} instead
 * of wrapping negative (process CPU time is unbounded).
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
        v = durationToNanosSaturating(d.get());
      }
    } catch (RuntimeException e) {
      v = -1L;
    }
    if (v < 0L) {
      v = sumThreadCpuNanos();
    }
    if (v < 0L) {
      return -1L;
    }
    if (v > lastNanos) {
      lastNanos = v;
    }
    return lastNanos;
  }

  /**
   * Saturating {@link Duration#toNanos()}: {@code Duration.toNanos}
   * throws {@link ArithmeticException} past {@code Long.MAX_VALUE}
   * ns, which previously demoted a huge process CPU time to the
   * fallback tier (a much smaller, unrelated quantity). Negative
   * durations map to the {@code -1} unavailable sentinel.
   */
  static long durationToNanosSaturating(Duration d) {
    if (d.isNegative()) {
      return -1L;
    }
    try {
      return Math.addExact(
          Math.multiplyExact(d.getSeconds(), 1_000_000_000L), d.getNano());
    } catch (ArithmeticException e) {
      return Long.MAX_VALUE;
    }
  }

  /**
   * Process CPU time as the saturating sum of every thread's CPU
   * time (threads with no reading yet contribute nothing). Returns
   * {@code -1} when thread CPU time is unsupported or no thread
   * yielded a reading.
   */
  static long sumThreadCpuNanos() {
    try {
      ThreadMXBean mx = ManagementFactory.getThreadMXBean();
      if (!mx.isThreadCpuTimeSupported()) {
        return -1L;
      }
      long sum = -1L;
      for (long id : mx.getAllThreadIds()) {
        long t = mx.getThreadCpuTime(id);
        if (t < 0L) {
          continue;
        }
        sum = sum < 0L ? t
            : (Long.MAX_VALUE - sum < t ? Long.MAX_VALUE : sum + t);
      }
      return sum;
    } catch (RuntimeException e) {
      return -1L;
    }
  }

  /**
   * Nanoseconds to picoseconds, saturating at {@code Long.MAX_VALUE}
   * (never wrapping negative); {@code -1} stays {@code -1}.
   */
  static long nanosToPicos(long ns) {
    if (ns < 0L) {
      return -1L;
    }
    return ns > Long.MAX_VALUE / 1000L ? Long.MAX_VALUE : ns * 1000L;
  }

  /** Process CPU time in picoseconds (the {@code getCPUTime} unit). */
  public static long cpuTimePicos() {
    return nanosToPicos(cpuTimeNanos());
  }

  /**
   * {@code getCPUTimePrecision} in picoseconds: pinned
   * {@code System.CPUTime.Posix.RUsage} computes
   * {@code round ((1e12::Integer) % clk_tck)} (Haskell {@code round}
   * is half-to-even) over the {@link #clockTicks()} tick rate.
   * Refuses loudly when the tick rate cannot be obtained
   * ({@code clk_tck <= 0}) instead of dividing by it.
   */
  public static long cpuTimePrecisionPicos() {
    long ticks = clockTicks();
    if (ticks <= 0L) {
      throw new IllegalStateException(
          "REFUSED: CpuTimeOps.cpuTimePrecisionPicos with clk_tck=" + ticks);
    }
    long q = 1_000_000_000_000L / ticks;
    long r = 1_000_000_000_000L % ticks;
    if (r > ticks - r || (r == ticks - r && (q & 1L) != 0L)) {
      q++;
    }
    return q;
  }

  // ---- clk_tck / getrusage FFM legs (pinned RUsage.hsc ABI) ----
  //
  // Note [RUsage ClkTck Getrusage FFM]
  // ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  // Pinned {@code System/CPUTime/Posix/RUsage.hsc} (base-4.22, store
  // vxm9dwf6isypzsjrn16fyhh8gr19y17h) declares
  // {@code foreign import ccall unsafe clk_tck :: CLong} (the tick
  // rate {@code getCpuTimePrecision} divides 1e12 by) and
  // {@code foreign import capi unsafe "getrusage" getrusage :: CInt ->
  // Ptr CRUsage -> IO CInt}, called only with {@code RUSAGE_SELF}
  // into an {@code allocaBytes (sizeof(struct rusage))} buffer, then
  // peeking {@code ru_utime}/{@code ru_stime} as {@code struct
  // timeval} ({@code tv_sec} as {@code CTime}, {@code tv_usec} as
  // {@code CSUSeconds}). Neither OS exposes a {@code clk_tck} symbol:
  // Darwin {@code CLK_TCK} is a compile-time macro (100) and glibc
  // {@code clk_tck} is {@code sysconf(_SC_CLK_TCK)}; both legs therefore
  // resolve the real tick rate through a libc {@code sysconf} downcall
  // with the per-OS {@code _SC_CLK_TCK} name (Darwin 3, unistd.h;
  // Linux 2, bits/confname.h enum _SC_ARG_MAX=0,_SC_CHILD_MAX=1,
  // _SC_CLK_TCK=2). No tick value is hardcoded.
  //
  // {@code struct rusage} is 144 bytes on both pinned LP64 profiles
  // (2 {@code timeval}s + 14 longs), but the {@code timeval} layouts
  // DIFFER inside that span, which is exactly why the layouts below are
  // selected per host OS and never reinterpreted across profiles:
  // Darwin ({@code sys/_types/_timeval.h}, Apple SDK 15.4) has
  // {@code tv_sec} {@code __darwin_time_t} (int64, @0 w8) and
  // {@code tv_usec} {@code __darwin_suseconds_t} = {@code __int32_t}
  // (@8 w4, 4 bytes tail padding; timeval 16); Linux glibc
  // ({@code bits/types/struct_timeval.h}, typesizes __SLONGWORD_TYPE)
  // has {@code tv_sec} {@code __time_t} (@0 w8) and {@code tv_usec}
  // {@code __suseconds_t} = long (@8 w8; timeval 16, no padding).
  // Reading a Darwin buffer with Linux widths (or the reverse) would
  // fold padding/garbage into {@code tv_usec}; this class never reads
  // the timeval at all — the host libc {@code getrusage} writes its
  // own native layout directly into the caller's slice, and Java only
  // enforces that the full pinned span fits, is writable, and does
  // not intersect a lifted cell. Unknown OS/arch refuses loudly.
  //
  // Binding is lazy and per symbol through
  // {@link PosixLibcLookup#candidates()} (explicit libraryLookup
  // against the frozen allowlisted candidates only; never
  // defaultLookup), with FFM {@code captureCallState("errno")} like
  // {@link PosixPidOps}. Failures mirror C: a -1 rc publishes the
  // captured errno to {@link DeviceErrno} (EINVAL placeholder when
  // the capture is empty, EINTR on Java interrupt) and returns -1;
  // a success preserves the errno cell exactly as a Java-side
  // non-publish (C leaves errno unspecified on success);
  // {@code who != RUSAGE_SELF} is out of the pinned contract and
  // publishes EINVAL returning -1 with no downcall and no writes.
  // Bad output addresses (null, non-native, closed owner, short or
  // out-of-segment span, read-only target, lifted intersection)
  // refuse loudly BEFORE any downcall, with no C-NULL punning.

  /** {@code RUSAGE_SELF} (0 on Darwin sys/resource.h and Linux). */
  public static final int RUSAGE_SELF = 0;

  /** One pinned host profile's rusage/clk_tck constants (bytes). */
  static final class Layout {
    final String name;
    final long rusageSize;
    final long tvSecWidth;
    final long tvUsecOff;
    final long tvUsecWidth;
    final int scClkTck;

    Layout(String name, long rusageSize, long tvSecWidth, long tvUsecOff,
        long tvUsecWidth, int scClkTck) {
      this.name = name;
      this.rusageSize = rusageSize;
      this.tvSecWidth = tvSecWidth;
      this.tvUsecOff = tvUsecOff;
      this.tvUsecWidth = tvUsecWidth;
      this.scClkTck = scClkTck;
    }
  }

  private static final Layout DARWIN64 = new Layout("darwin64", 144L, 8L, 8L, 4L, 3);
  private static final Layout LINUX64 = new Layout("linux64", 144L, 8L, 8L, 8L, 2);

  /** The pinned layout for this JVM; refuses loudly elsewhere. */
  static Layout layout() {
    return layoutFor(
        System.getProperty("os.name", ""), System.getProperty("os.arch", ""));
  }

  /**
   * The pinned layout for an explicit {@code os.name}/{@code os.arch}
   * probe (hermetic seam for checks; OS detection mirrors
   * {@link PosixStatFieldsOps#layoutFor}). LP64 Darwin/Linux only.
   */
  static Layout layoutFor(String os, String arch) {
    if (os == null || arch == null) {
      throw new IllegalStateException(
          "REFUSED: CpuTimeOps has no pinned rusage/clk_tck layout for null os/arch");
    }
    String lower = os.toLowerCase(java.util.Locale.ROOT);
    boolean lp64 = arch.equals("aarch64") || arch.equals("arm64")
        || arch.equals("x86_64") || arch.equals("amd64");
    if ((lower.contains("mac") || lower.contains("darwin")) && lp64) {
      return DARWIN64;
    }
    if (lower.contains("linux") && lp64) {
      return LINUX64;
    }
    throw new IllegalStateException(
        "REFUSED: CpuTimeOps has no pinned rusage/clk_tck layout for os.name="
            + os + " os.arch=" + arch);
  }

  @SuppressWarnings("restricted")
  private static final java.lang.foreign.StructLayout CAPTURE_LAYOUT =
      java.lang.foreign.Linker.Option.captureStateLayout();

  private static volatile java.lang.invoke.MethodHandle sysconfHandle;
  private static volatile java.lang.invoke.MethodHandle getrusageHandle;

  @SuppressWarnings("restricted")
  private static java.lang.invoke.MethodHandle sysconfOp() {
    java.lang.invoke.MethodHandle h = sysconfHandle;
    if (h == null) {
      synchronized (CpuTimeOps.class) {
        h = sysconfHandle;
        if (h == null) {
          h = bind("sysconf",
              java.lang.foreign.FunctionDescriptor.of(
                  java.lang.foreign.ValueLayout.JAVA_LONG,
                  java.lang.foreign.ValueLayout.JAVA_INT));
          sysconfHandle = h;
        }
      }
    }
    if (h == null) {
      throw new IllegalStateException(
          "REFUSED: CpuTimeOps.clockTicks has no libc sysconf binding on this JVM");
    }
    return h;
  }

  @SuppressWarnings("restricted")
  private static java.lang.invoke.MethodHandle getrusageOp() {
    java.lang.invoke.MethodHandle h = getrusageHandle;
    if (h == null) {
      synchronized (CpuTimeOps.class) {
        h = getrusageHandle;
        if (h == null) {
          h = bind("getrusage",
              java.lang.foreign.FunctionDescriptor.of(
                  java.lang.foreign.ValueLayout.JAVA_INT,
                  java.lang.foreign.ValueLayout.JAVA_INT,
                  java.lang.foreign.ValueLayout.ADDRESS));
          getrusageHandle = h;
        }
      }
    }
    if (h == null) {
      throw new IllegalStateException(
          "REFUSED: CpuTimeOps.getRUsage has no libc getrusage binding on this JVM");
    }
    return h;
  }

  /** First allowlisted candidate providing {@code symbol} wins; null when unbound. */
  @SuppressWarnings("restricted")
  private static java.lang.invoke.MethodHandle bind(
      String symbol, java.lang.foreign.FunctionDescriptor desc) {
    PosixFdOps.requireNativeAccess();
    for (String candidate : PosixLibcLookup.candidates()) {
      java.lang.foreign.SymbolLookup lookup;
      try {
        lookup = java.lang.foreign.SymbolLookup.libraryLookup(
            candidate, java.lang.foreign.Arena.global());
      } catch (RuntimeException e) {
        continue;
      }
      var found = lookup.find(symbol);
      if (found.isPresent()) {
        try {
          return java.lang.foreign.Linker.nativeLinker().downcallHandle(
              found.get(), desc,
              java.lang.foreign.Linker.Option.captureCallState("errno"));
        } catch (RuntimeException e) {
          return null;
        }
      }
    }
    return null;
  }

  /**
   * {@code clk_tck}: ticks per second via {@code sysconf(_SC_CLK_TCK)}
   * (see Note [RUsage ClkTck Getrusage FFM]). Returns the kernel's
   * value verbatim on success (errno cell preserved); on -1 publishes
   * the captured errno (EINVAL when empty) and returns -1, exactly
   * how C callers disambiguate sysconf errors. Refuses loudly on an
   * unpinned profile or when no allowlisted libc binds sysconf.
   */
  public static long clockTicks() {
    Layout layout = layout();
    java.lang.invoke.MethodHandle h = sysconfOp();
    try (var arena = java.lang.foreign.Arena.ofConfined()) {
      java.lang.foreign.MemorySegment state = arena.allocate(CAPTURE_LAYOUT);
      long rc = (long) h.invokeExact(state, layout.scClkTck);
      if (rc < 0L) {
        int captured = state.get(java.lang.foreign.ValueLayout.JAVA_INT, 0L);
        DeviceErrno.set(captured != 0 ? captured : DeviceErrno.EINVAL);
        return -1L;
      }
      return rc;
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      DeviceErrno.set(DeviceErrno.EINTR);
      return -1L;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable e) {
      throw new IllegalStateException(
          "REFUSED: CpuTimeOps.clockTicks downcall failed: " + e, e);
    }
  }

  /**
   * {@code getrusage(who, out)} for {@code RUSAGE_SELF} only: the host
   * libc writes its native {@code struct rusage} (144 bytes on both
   * pinned LP64 profiles; {@code tv_usec} width differs per profile,
   * see the Note) directly into the caller's native slice. Returns 0
   * on success (errno cell preserved); on a kernel -1 publishes the
   * captured errno (EINVAL when empty) and returns -1. Any other
   * {@code who} publishes EINVAL and returns -1 with no downcall and
   * no writes. A null/non-native/closed/read-only/short/lifted output
   * span refuses loudly before any downcall.
   */
  public static int getRUsage(int who, Addr out) {
    Layout layout = layout();
    if (who != RUSAGE_SELF) {
      DeviceErrno.set(DeviceErrno.EINVAL);
      return -1;
    }
    java.lang.invoke.MethodHandle h = getrusageOp();
    java.lang.foreign.MemorySegment slice = rusageSlice(out, layout);
    try (var arena = java.lang.foreign.Arena.ofConfined()) {
      java.lang.foreign.MemorySegment state = arena.allocate(CAPTURE_LAYOUT);
      int rc = (int) h.invokeExact(state, who, slice);
      if (rc < 0) {
        int captured = state.get(java.lang.foreign.ValueLayout.JAVA_INT, 0L);
        DeviceErrno.set(captured != 0 ? captured : DeviceErrno.EINVAL);
        return -1;
      }
      return rc;
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      DeviceErrno.set(DeviceErrno.EINTR);
      return -1;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable e) {
      throw new IllegalStateException(
          "REFUSED: CpuTimeOps.getRUsage downcall failed: " + e, e);
    }
  }

  /** Bounded writable rusage slice; see {@link #getRUsage} refusal contract. */
  @SuppressWarnings("restricted")
  private static java.lang.foreign.MemorySegment rusageSlice(Addr out, Layout layout) {
    if (out == null) {
      throw new IllegalStateException("REFUSED: getRUsage with null Addr");
    }
    if (out.profile() != Addr.Profile.NATIVE) {
      throw new IllegalStateException(
          "REFUSED: getRUsage needs a native Addr, have " + out.profile());
    }
    if (!(out.owner instanceof NativeSegment seg) || seg.isClosed()) {
      throw new IllegalStateException("REFUSED: getRUsage owner closed or missing");
    }
    long base = out.token;
    long len = layout.rusageSize;
    long size = seg.byteSize();
    if (base < 0 || len < 0 || base > size || len > size - base) {
      throw new IllegalStateException(
          "REFUSED: getRUsage rusage span over [" + base + ",+" + len
              + ") outside 0.." + size + " (" + layout.name + ")");
    }
    if (seg.segment().isReadOnly()) {
      throw new IllegalStateException(
          "REFUSED: getRUsage rusage target is read-only; refusing output span ["
              + base + ",+" + len + ")");
    }
    out.refuseIfLiftedIntersect("getRUsage rusage", base, len);
    return seg.segment().asSlice(base, len);
  }
}
