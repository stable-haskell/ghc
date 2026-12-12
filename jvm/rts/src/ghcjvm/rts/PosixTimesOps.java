// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Real libc {@code time}/{@code times} legs and the pinned
 * {@code CLOCKS_PER_SEC} constant for unix-2.8.8.0
 * {@code System.Posix.Time} / {@code System.Posix.Process.Common}
 * (slot statclock54): {@code time} writes its native {@code time_t}
 * (8 bytes) into a caller native span when given one, {@code times}
 * writes its native {@code struct tms} (32 bytes) into the caller's
 * native span; the host libc owns every write into those slices
 * (this class never writes them in Java).
 *
 * <p>Binding is lazy per symbol through {@link PosixLibcLookup#candidates()}
 * with FFM {@code captureCallState("errno")}, exactly like
 * {@link TimeClockOps}. A -1 result publishes the captured errno to
 * {@link DeviceErrno} (EINVAL placeholder when the capture is empty,
 * EINTR on Java interrupt) and returns -1; a success preserves the
 * errno cell exactly (C leaves errno unspecified on success). Bad
 * output spans (null where a span is required, non-native, closed
 * owner, short or out-of-segment span, read-only target, lifted
 * intersection) refuse loudly BEFORE any downcall and before any
 * mutation, with no C-NULL punning beyond the pinned {@code time}
 * null-pointer shape.
 */
public final class PosixTimesOps {
  private PosixTimesOps() {}

  // ---- time / times / __hsunix_clocks_per_second FFM legs ----
  //
  // Note [Unix Time Times ClocksPerSecond FFM]
  // ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  // Pinned unix-2.8.8.0 {@code System/Posix/Time.hs} declares
  // {@code foreign import capi unsafe "HsUnix.h time"
  // c_time :: Ptr CTime -> IO CTime} and pinned JSTG
  // ({@code System.Posix.Time}) shows its sole caller
  // {@code epochTime} passing exactly {@code nullPtr} (the
  // {@code null-addr} literal) behind the state token, result rep
  // {@code int64}; {@code epochTime} is
  // {@code throwErrnoIfMinus1 "epochTime" (c_time nullPtr)}.
  // {@code System/Posix/Process/Common.hsc} declares
  // {@code foreign import capi unsafe "HsUnix.h times"
  // c_times :: Ptr CTms -> IO CClock} with
  // {@code data {-# CTYPE "struct tms" #-} CTms}, called only into
  // {@code allocaBytes (#const sizeof(struct tms))} and compared
  // against -1 via {@code throwErrnoIfMinus1}; pinned JSTG shows
  // result rep {@code word64} (CClock) over the byte-array address.
  // The sibling {@code c_clocks_per_sec :: CClock} is
  // {@code foreign import capi unsafe
  // "HsUnix.h __hsunix_clocks_per_second"} (pinned JSTG result rep
  // {@code word64}, state token only), implemented in
  // {@code cbits/HsUnix.c} as {@code return CLOCKS_PER_SEC;} under
  // {@code #ifdef HAVE_CLOCKS_PER_SEC} — a compile-time macro, so
  // there is no libc symbol to downcall and the value is pinned
  // per profile below (the {@code hsClockRealtime} discipline).
  //
  // Per-OS pins (LP64 only): {@code time_t} is int64 w8 on both
  // profiles (Darwin {@code __darwin_time_t} = long; glibc
  // {@code __time_t} = long), so a non-null {@code time} output span
  // is exactly 8 writable bytes. {@code struct tms} is four
  // {@code clock_t} fields ({@code tms_utime}, {@code tms_stime},
  // {@code tms_cutime}, {@code tms_cstime}) of width 8 on both
  // profiles (Darwin {@code sys/times.h}, {@code clock_t} =
  // {@code unsigned long}; glibc {@code sys/times.h}, {@code clock_t}
  // = long), hence 32 bytes with no padding on either; the host
  // libc writes its own layout and Java only enforces the span.
  // {@code CLOCKS_PER_SEC} is 1000000 on both profiles (Darwin
  // {@code _time.h}: {@code ((clock_t)1000000)} under the default
  // {@code __DARWIN_UNIX03}; glibc {@code bits/time.h}:
  // {@code ((__clock_t)1000000)}). It is NOT {@code CLK_TCK} (100
  // on both profiles, the unit {@code times} fields are counted
  // in): {@code CLOCKS_PER_SEC} is the {@code clock(3)} unit the
  // pinned wrapper returns, and conflating the two would scale
  // every {@code clocksPerSec} conversion by 10000.
  //
  // {@code clock_t} signedness differs (Darwin unsigned long,
  // glibc long) but the bits coincide: the FFM descriptor returns
  // JAVA_LONG and the raw bits are forwarded verbatim (Haskell
  // CClock is word64; the -1 error sentinel is all-ones on both).
  // On error libc does not write the output span; this class never
  // writes it in Java either.
  //
  // Binding is lazy and per symbol through
  // {@link PosixLibcLookup#candidates()} (explicit libraryLookup
  // against the frozen allowlisted candidates only; never
  // defaultLookup), with FFM {@code captureCallState("errno")}
  // exactly like {@link TimeClockOps}. {@code time}/{@code times}
  // are pure clock reads: no filesystem, network, or ambient
  // authority beyond the allowlisted libc symbols themselves.

  /** One pinned host profile's time/tms/clocks constants (bytes). */
  static final class Layout {
    final String name;
    final long timeSize;
    final long tmsSize;
    final long clocksPerSec;

    Layout(String name, long timeSize, long tmsSize, long clocksPerSec) {
      this.name = name;
      this.timeSize = timeSize;
      this.tmsSize = tmsSize;
      this.clocksPerSec = clocksPerSec;
    }
  }

  private static final Layout DARWIN64 = new Layout("darwin64", 8L, 32L, 1000000L);
  private static final Layout LINUX64 = new Layout("linux64", 8L, 32L, 1000000L);

  /** The pinned layout for this JVM; refuses loudly elsewhere. */
  static Layout layout() {
    return layoutFor(
        System.getProperty("os.name", ""), System.getProperty("os.arch", ""));
  }

  /**
   * The pinned layout for an explicit {@code os.name}/{@code os.arch}
   * probe (hermetic seam for checks; OS detection mirrors
   * {@link TimeClockOps#layoutFor}). LP64 Darwin/Linux only.
   */
  static Layout layoutFor(String os, String arch) {
    if (os == null || arch == null) {
      throw new IllegalStateException(
          "REFUSED: PosixTimesOps has no pinned time/tms layout for null os/arch");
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
        "REFUSED: PosixTimesOps has no pinned time/tms layout for os.name="
            + os + " os.arch=" + arch);
  }

  /**
   * {@code __hsunix_clocks_per_second}: the pinned
   * {@code CLOCKS_PER_SEC} macro value for this profile (1000000
   * on Darwin64 and Linux64; see the Note). A constant leg: no
   * downcall, no errno publish, so the errno cell is preserved.
   */
  public static long clocksPerSecond() {
    return layout().clocksPerSec;
  }

  @SuppressWarnings("restricted")
  private static final java.lang.foreign.StructLayout CAPTURE_LAYOUT =
      java.lang.foreign.Linker.Option.captureStateLayout();

  private static volatile java.lang.invoke.MethodHandle timeHandle;
  private static volatile java.lang.invoke.MethodHandle timesHandle;

  @SuppressWarnings("restricted")
  private static java.lang.invoke.MethodHandle timeOp() {
    java.lang.invoke.MethodHandle h = timeHandle;
    if (h == null) {
      synchronized (PosixTimesOps.class) {
        h = timeHandle;
        if (h == null) {
          h = bind("time",
              java.lang.foreign.FunctionDescriptor.of(
                  java.lang.foreign.ValueLayout.JAVA_LONG,
                  java.lang.foreign.ValueLayout.ADDRESS));
          timeHandle = h;
        }
      }
    }
    if (h == null) {
      throw new IllegalStateException(
          "REFUSED: PosixTimesOps.time has no libc time binding on this JVM");
    }
    return h;
  }

  @SuppressWarnings("restricted")
  private static java.lang.invoke.MethodHandle timesOp() {
    java.lang.invoke.MethodHandle h = timesHandle;
    if (h == null) {
      synchronized (PosixTimesOps.class) {
        h = timesHandle;
        if (h == null) {
          h = bind("times",
              java.lang.foreign.FunctionDescriptor.of(
                  java.lang.foreign.ValueLayout.JAVA_LONG,
                  java.lang.foreign.ValueLayout.ADDRESS));
          timesHandle = h;
        }
      }
    }
    if (h == null) {
      throw new IllegalStateException(
          "REFUSED: PosixTimesOps.times has no libc times binding on this JVM");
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

  private static long downcall(
      java.lang.invoke.MethodHandle handle, String op,
      java.lang.foreign.MemorySegment slice) {
    try (var arena = java.lang.foreign.Arena.ofConfined()) {
      @SuppressWarnings("restricted")
      java.lang.foreign.MemorySegment state = arena.allocate(CAPTURE_LAYOUT);
      long rc = (long) handle.invokeExact(state, slice);
      if (rc == -1L) {
        int captured = state.get(java.lang.foreign.ValueLayout.JAVA_INT, 0L);
        DeviceErrno.set(captured != 0 ? captured : DeviceErrno.EINVAL);
        return -1L;
      }
      return rc;
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      DeviceErrno.set(DeviceErrno.EINTR);
      return -1L;
    } catch (Throwable e) {
      // Wrap every downcall failure (incl. FFM IllegalStateException from a
      // racing closed segment) as REFUSED; never leak a bare FFM refusal.
      throw new IllegalStateException(
          "REFUSED: PosixTimesOps." + op + " downcall failed: " + e, e);
    }
  }

  /**
   * {@code time(tloc)}: with a null {@code tloc} (Java {@code null}
   * or {@link Addr#nullAddr()}, exactly how pinned {@code epochTime}
   * passes {@code nullPtr}) the libc writes nothing and the seconds
   * value comes back in the return register; with a native
   * {@code tloc} the host libc writes its native {@code time_t}
   * (8 bytes on both pinned LP64 profiles; see the Note) directly
   * into the caller's slice. Returns the seconds value on success
   * (errno cell preserved); on a kernel -1 publishes the captured
   * errno (EINVAL when empty) and returns -1. Any other address
   * (non-zero pure token, static/managed, closed/read-only/short/
   * lifted native span) refuses loudly before any downcall.
   */
  @SuppressWarnings("restricted")
  public static long time(Addr tloc) {
    Layout layout = layout();
    java.lang.foreign.MemorySegment slice;
    if (tloc == null
        || (tloc.profile() == Addr.Profile.PURE && tloc.token == 0L)) {
      slice = java.lang.foreign.MemorySegment.NULL;
    } else {
      slice = writableSpanSlice(tloc, layout, layout.timeSize, "time", "time");
    }
    return downcall(timeOp(), "time", slice);
  }

  /**
   * {@code times(buf)}: the host libc writes its native
   * {@code struct tms} (32 bytes on both pinned LP64 profiles; see
   * the Note) directly into the caller's native slice and returns
   * the elapsed {@code clock_t} bits verbatim. Returns the elapsed
   * value on success (errno cell preserved); on a kernel -1
   * publishes the captured errno (EINVAL when empty) and returns
   * -1. The pinned caller always passes an {@code allocaBytes}
   * span, so a null/non-native/closed/read-only/short/lifted
   * output refuses loudly before any downcall (no C-NULL punning).
   */
  @SuppressWarnings("restricted")
  public static long times(Addr buf) {
    Layout layout = layout();
    var slice = writableSpanSlice(buf, layout, layout.tmsSize, "times", "tms");
    return downcall(timesOp(), "times", slice);
  }

  /** Bounded writable span slice; see the refusal contract above. */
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
