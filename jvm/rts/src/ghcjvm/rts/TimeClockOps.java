// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Real libc {@code clock_gettime}/{@code clock_getres}/{@code gettimeofday}
 * legs for pinned
 * time-1.15 {@code Data.Time.Clock.Internal.CTimespec} (and the base
 * {@code System.CPUTime.Posix.ClockGetTime} shape): the caller provides
 * a genuine writable {@code struct timespec} span ({@code tv_sec} then
 * {@code tv_nsec}) as a native {@link Addr}; the host libc writes its
 * own native layout into that slice. No Java-side timestamp fabrication
 * (unlike {@link MonotonicClock}, which is {@code nanoTime} only).
 *
 * <p>See Note [CTimespec ClockGettime ClockGetres FFM] below. Binding is
 * lazy per symbol through {@link PosixLibcLookup#candidates()} with FFM
 * {@code captureCallState("errno")}, exactly like {@link CpuTimeOps}.
 * A -1 rc publishes the captured errno to {@link DeviceErrno} (EINVAL
 * placeholder when the capture is empty, EINTR on Java interrupt) and
 * returns -1; a success preserves the errno cell exactly (C leaves
 * errno unspecified on success). Bad output spans (null, non-native,
 * closed owner, short or out-of-segment span, read-only target, lifted
 * intersection) refuse loudly BEFORE any downcall and before any
 * mutation, with no C-NULL punning.
 */
public final class TimeClockOps {
  private TimeClockOps() {}

  // ---- clock_gettime / clock_getres FFM legs (pinned CTimespec.hsc ABI) ----
  //
  // Note [CTimespec ClockGettime ClockGetres FFM]
  // ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  // Pinned time-1.15 {@code lib/Data/Time/Clock/Internal/CTimespec.hsc}
  // declares {@code foreign import capi unsafe "time.h clock_gettime"
  // clock_gettime :: ClockID -> Ptr CTimespec -> IO CInt} (and the
  // sibling {@code clock_getres}), called only into an Haskell
  // {@code alloca} span and then peeked via the {@code Storable
  // CTimespec} instance: {@code sizeOf = #{size struct timespec}},
  // {@code alignment = alignment (undefined :: CLong)}, fields
  // {@code tv_sec} (CTime) then {@code tv_nsec} (CLong). Pinned JSTG
  // (time-1.15 docset, profile stable-ghc-9.14/jvm64) confirms
  // {@code sizeOf} literal 16 and {@code clock_REALTIME} returning a
  // W32# word; pinned {@code lib/include/HsTime.h} defines
  // {@code HS_CLOCK_REALTIME (uintptr_t)(CLOCK_REALTIME)}.
  //
  // Per-OS pins (LP64 only): Darwin {@code sys/_types/_timespec.h}
  // {@code struct timespec { __darwin_time_t tv_sec; long tv_nsec; }}
  // (int64 @0, long @8, size 16) and {@code _time.h} enumerates
  // {@code clockid_t} with {@code CLOCK_REALTIME = 0}; Linux glibc
  // {@code bits/types/struct_timespec.h} {@code { __time_t tv_sec;
  // __suseconds_t tv_nsec as long }} (int64 @0, long @8, size 16) and
  // {@code bits/time.h} enumerates {@code CLOCK_REALTIME = 0}. Both
  // layouts therefore coincide at 16 bytes with 8-byte fields; they are
  // still selected per host OS (never reinterpreted across profiles)
  // and unknown OS/arch refuses loudly. {@code clockid_t} is a 32-bit
  // C enum on both profiles, so the downcall passes JAVA_INT verbatim:
  // the clock id is forwarded unchecked and the kernel itself answers
  // -1/EINVAL for an unknown id, exactly as in C (the Haskell side
  // passes clock_REALTIME for getSystemTime/realtimeRes and a
  // CLOCK_TAI-derived id where present). On error libc does not write
  // the span; this class never writes it in Java either.
  //
  // Binding is lazy and per symbol through
  // {@link PosixLibcLookup#candidates()} (explicit libraryLookup
  // against the frozen allowlisted candidates only; never
  // defaultLookup), with FFM {@code captureCallState("errno")} like
  // {@link CpuTimeOps}. clock_gettime/clock_getres are pure clock
  // reads: no filesystem, network, or ambient authority is exercised
  // beyond the allowlisted libc symbol itself.

  /** One pinned host profile's timespec/clock constants (bytes). */
  static final class Layout {
    final String name;
    final long timespecSize;
    final long tvSecOff;
    final long tvSecWidth;
    final long tvNsecOff;
    final long tvNsecWidth;
    final int clockRealtime;
    final long timevalSize;
    final long tvUsecOff;
    final long tvUsecWidth;

    Layout(String name, long timespecSize, long tvSecOff, long tvSecWidth,
        long tvNsecOff, long tvNsecWidth, int clockRealtime,
        long timevalSize, long tvUsecOff, long tvUsecWidth) {
      this.name = name;
      this.timespecSize = timespecSize;
      this.tvSecOff = tvSecOff;
      this.tvSecWidth = tvSecWidth;
      this.tvNsecOff = tvNsecOff;
      this.tvNsecWidth = tvNsecWidth;
      this.clockRealtime = clockRealtime;
      this.timevalSize = timevalSize;
      this.tvUsecOff = tvUsecOff;
      this.tvUsecWidth = tvUsecWidth;
    }
  }

  // timeval pins (see Note [CTimeval Gettimeofday FFM] on gettimeofday):
  // Darwin tv_usec is __int32_t @8 w4 (16B with tail padding); Linux
  // tv_usec is long @8 w8 (16B). tv_sec is int64 @0 w8 on both.
  private static final Layout DARWIN64 =
      new Layout("darwin64", 16L, 0L, 8L, 8L, 8L, 0, 16L, 8L, 4L);
  private static final Layout LINUX64 =
      new Layout("linux64", 16L, 0L, 8L, 8L, 8L, 0, 16L, 8L, 8L);

  /** The pinned layout for this JVM; refuses loudly elsewhere. */
  static Layout layout() {
    return layoutFor(
        System.getProperty("os.name", ""), System.getProperty("os.arch", ""));
  }

  /**
   * The pinned layout for an explicit {@code os.name}/{@code os.arch}
   * probe (hermetic seam for checks; OS detection mirrors
   * {@link CpuTimeOps#layoutFor}). LP64 Darwin/Linux only.
   */
  static Layout layoutFor(String os, String arch) {
    if (os == null || arch == null) {
      throw new IllegalStateException(
          "REFUSED: TimeClockOps has no pinned timespec/clock layout for null os/arch");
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
        "REFUSED: TimeClockOps has no pinned timespec/clock layout for os.name="
            + os + " os.arch=" + arch);
  }

  /**
   * {@code HS_CLOCK_REALTIME}: the pinned {@code (uintptr_t)
   * CLOCK_REALTIME} value for this profile (0 on Darwin64 and Linux64;
   * see the Note). Returned through the layout so class-loading never
   * probes the OS eagerly.
   */
  public static int hsClockRealtime() {
    return layout().clockRealtime;
  }

  @SuppressWarnings("restricted")
  private static final java.lang.foreign.StructLayout CAPTURE_LAYOUT =
      java.lang.foreign.Linker.Option.captureStateLayout();

  private static volatile java.lang.invoke.MethodHandle clockGettimeHandle;
  private static volatile java.lang.invoke.MethodHandle clockGetresHandle;
  private static volatile java.lang.invoke.MethodHandle gettimeofdayHandle;

  @SuppressWarnings("restricted")
  private static java.lang.invoke.MethodHandle clockGettimeOp() {
    java.lang.invoke.MethodHandle h = clockGettimeHandle;
    if (h == null) {
      synchronized (TimeClockOps.class) {
        h = clockGettimeHandle;
        if (h == null) {
          h = bind("clock_gettime",
              java.lang.foreign.FunctionDescriptor.of(
                  java.lang.foreign.ValueLayout.JAVA_INT,
                  java.lang.foreign.ValueLayout.JAVA_INT,
                  java.lang.foreign.ValueLayout.ADDRESS));
          clockGettimeHandle = h;
        }
      }
    }
    if (h == null) {
      throw new IllegalStateException(
          "REFUSED: TimeClockOps.clockGettime has no libc clock_gettime binding on this JVM");
    }
    return h;
  }

  @SuppressWarnings("restricted")
  private static java.lang.invoke.MethodHandle clockGetresOp() {
    java.lang.invoke.MethodHandle h = clockGetresHandle;
    if (h == null) {
      synchronized (TimeClockOps.class) {
        h = clockGetresHandle;
        if (h == null) {
          h = bind("clock_getres",
              java.lang.foreign.FunctionDescriptor.of(
                  java.lang.foreign.ValueLayout.JAVA_INT,
                  java.lang.foreign.ValueLayout.JAVA_INT,
                  java.lang.foreign.ValueLayout.ADDRESS));
          clockGetresHandle = h;
        }
      }
    }
    if (h == null) {
      throw new IllegalStateException(
          "REFUSED: TimeClockOps.clockGetres has no libc clock_getres binding on this JVM");
    }
    return h;
  }

  @SuppressWarnings("restricted")
  private static java.lang.invoke.MethodHandle gettimeofdayOp() {
    java.lang.invoke.MethodHandle h = gettimeofdayHandle;
    if (h == null) {
      synchronized (TimeClockOps.class) {
        h = gettimeofdayHandle;
        if (h == null) {
          h = bind("gettimeofday",
              java.lang.foreign.FunctionDescriptor.of(
                  java.lang.foreign.ValueLayout.JAVA_INT,
                  java.lang.foreign.ValueLayout.ADDRESS,
                  java.lang.foreign.ValueLayout.ADDRESS));
          gettimeofdayHandle = h;
        }
      }
    }
    if (h == null) {
      throw new IllegalStateException(
          "REFUSED: TimeClockOps.gettimeofday has no libc gettimeofday binding on this JVM");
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

  private static int downcall(
      java.lang.invoke.MethodHandle handle, String op, int clockId,
      java.lang.foreign.MemorySegment slice) {
    try (var arena = java.lang.foreign.Arena.ofConfined()) {
      java.lang.foreign.MemorySegment state = arena.allocate(CAPTURE_LAYOUT);
      int rc = (int) handle.invokeExact(state, clockId, slice);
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
    } catch (Throwable e) {
      // Wrap every downcall failure (incl. FFM IllegalStateException from a
      // racing closed segment) as REFUSED; never leak a bare FFM refusal.
      throw new IllegalStateException(
          "REFUSED: TimeClockOps." + op + " downcall failed: " + e, e);
    }
  }

  private static int downcallTimeval(
      java.lang.invoke.MethodHandle handle,
      java.lang.foreign.MemorySegment slice) {
    try (var arena = java.lang.foreign.Arena.ofConfined()) {
      java.lang.foreign.MemorySegment state = arena.allocate(CAPTURE_LAYOUT);
      int rc = (int) handle.invokeExact(
          state, slice, java.lang.foreign.MemorySegment.NULL);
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
    } catch (Throwable e) {
      throw new IllegalStateException(
          "REFUSED: TimeClockOps.gettimeofday downcall failed: " + e, e);
    }
  }

  /**
   * {@code clock_gettime(clockId, out)}: the host libc writes its
   * native {@code struct timespec} (16 bytes on both pinned LP64
   * profiles; see the Note) directly into the caller's native slice.
   * Returns 0 on success (errno cell preserved); on a kernel -1
   * publishes the captured errno (EINVAL when empty) and returns -1.
   * The clock id is forwarded verbatim (unknown ids are the kernel's
   * -1/EINVAL, as in C). A null/non-native/closed/read-only/short/
   * lifted output span refuses loudly before any downcall.
   */
  public static int clockGettime(int clockId, Addr out) {
    // Validate the span before resolving the binding or downcalling.
    var slice = timespecSlice(out, layout(), "clockGettime");
    return downcall(clockGettimeOp(), "clockGettime", clockId, slice);
  }

  /**
   * {@code clock_getres(clockId, out)}: same contract as
   * {@link #clockGettime}, writing the clock's resolution timespec
   * (pinned {@code clockGetRes}: -1 rc surfaces the captured errno).
   */
  public static int clockGetres(int clockId, Addr out) {
    var slice = timespecSlice(out, layout(), "clockGetres");
    return downcall(clockGetresOp(), "clockGetres", clockId, slice);
  }

  // Note [CTimeval Gettimeofday FFM]
  // ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  // Pinned time-1.15 {@code lib/Data/Time/Clock/Internal/CTimeval.hs}
  // declares {@code foreign import capi unsafe "sys/time.h gettimeofday"
  // gettimeofday :: Ptr CTimeval -> Ptr () -> IO CInt} with
  // {@code Storable CTimeval}: {@code sizeOf = 2 * sizeOf CLong} (16 on
  // LP64; pinned JSTG confirms the literal 16), fields {@code tv_sec}
  // then {@code tv_usec} peeked as {@code CLong} elements. Its only
  // pinned caller {@code getCTimeval} passes {@code nullPtr} as the
  // timezone argument: {@code gettimeofday ptval nullPtr}. Per-OS
  // native layouts coincide at 16 bytes but differ in tv_usec width:
  // Darwin {@code sys/_types/_timeval.h} {@code tv_sec} int64 @0,
  // {@code tv_usec} {@code __int32_t} @8 w4 (tail padding); Linux glibc
  // {@code bits/types/struct_timeval.h} {@code tv_sec} @0 w8,
  // {@code tv_usec} long @8 w8. The host libc writes its own native
  // layout into the caller's slice; Java only enforces the full
  // 16-byte writable span (never reinterprets fields). The timezone
  // argument is therefore C NULL ONLY: this class deliberately does
  // not model {@code struct timezone} and refuses any non-null Addr
  // before any downcall or mutation.
  //
  // Note [TimeClockOps Downcall Refusal Wrap]
  // ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  // Downcall failures must always surface as REFUSED-prefixed
  // IllegalStateException. Previously an FFM IllegalStateException
  // (e.g. a segment closed racing the validated slice) was rethrown
  // bare, leaking a non-REFUSED refusal past the class contract.

  /**
   * {@code gettimeofday(out, timezone)}: the host libc writes its
   * native {@code struct timeval} (16 bytes on both pinned LP64
   * profiles; see Note [CTimeval Gettimeofday FFM]) directly into the
   * caller's native slice. {@code timezone} must be C NULL (Java
   * {@code null} or {@link Addr#nullAddr()}, exactly how pinned
   * {@code getCTimeval} passes {@code nullPtr}); any other Addr
   * refuses loudly before any downcall, mutation, or errno publish.
   * Returns 0 on success (errno cell preserved); on a kernel -1
   * publishes the captured errno (EINVAL when empty) and returns -1.
   * A null/non-native/closed/read-only/short/lifted output span
   * refuses loudly before any downcall.
   */
  public static int gettimeofday(Addr out, Addr timezone) {
    requireNullTimezone(timezone, "gettimeofday");
    var slice = timevalSlice(out, layout(), "gettimeofday");
    return downcallTimeval(gettimeofdayOp(), slice);
  }

  private static void requireNullTimezone(Addr timezone, String op) {
    if (timezone == null) {
      return;
    }
    if (timezone.profile() == Addr.Profile.PURE && timezone.token == 0L) {
      return;
    }
    throw new IllegalStateException(
        "REFUSED: " + op + " timezone must be null (pinned CTimeval "
            + "getCTimeval passes nullPtr), have " + timezone.profile()
            + " token=" + timezone.token);
  }

  /** Bounded writable timespec slice; see the refusal contract above. */
  @SuppressWarnings("restricted")
  private static java.lang.foreign.MemorySegment timespecSlice(
      Addr out, Layout layout, String op) {
    return writableSpanSlice(out, layout, layout.timespecSize, op, "timespec");
  }

  /** Bounded writable timeval slice; see {@link #gettimeofday}. */
  @SuppressWarnings("restricted")
  private static java.lang.foreign.MemorySegment timevalSlice(
      Addr out, Layout layout, String op) {
    return writableSpanSlice(out, layout, layout.timevalSize, op, "timeval");
  }

  @SuppressWarnings("restricted")
  private static java.lang.foreign.MemorySegment writableSpanSlice(
      Addr out, Layout layout, long len, String op, String what) {
    if (out == null) {
      throw new IllegalStateException("REFUSED: " + op + " with null Addr");
    }
    if (out.profile() != Addr.Profile.NATIVE) {
      throw new IllegalStateException(
          "REFUSED: " + op + " needs a native Addr, have " + out.profile());
    }
    if (!(out.owner instanceof NativeSegment seg) || seg.isClosed()) {
      throw new IllegalStateException("REFUSED: " + op + " owner closed or missing");
    }
    long base = out.token;
    long size = seg.byteSize();
    if (base < 0 || len < 0 || base > size || len > size - base) {
      throw new IllegalStateException(
          "REFUSED: " + op + " " + what + " span over [" + base + ",+" + len
              + ") outside 0.." + size + " (" + layout.name + ")");
    }
    if (seg.segment().isReadOnly()) {
      throw new IllegalStateException(
          "REFUSED: " + op + " " + what + " target is read-only; refusing output span ["
              + base + ",+" + len + ")");
    }
    out.refuseIfLiftedIntersect(op + " " + what, base, len);
    return seg.segment().asSlice(base, len);
  }
}
