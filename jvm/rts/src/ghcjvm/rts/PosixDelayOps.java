// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.FunctionDescriptor;
import java.lang.foreign.Linker;
import java.lang.foreign.MemorySegment;
import java.lang.foreign.SymbolLookup;
import java.lang.foreign.ValueLayout;
import java.lang.invoke.MethodHandle;

/**
 * Safe native {@code sleep}/{@code nanosleep} legs for the pinned
 * unix-2.8.8.0 {@code System.Posix.Unistd} rows (slot delay61):
 * {@code ccall safe "sleep" :: CUInt -> IO CUInt} and
 * {@code capi safe "HsUnix.h nanosleep" :: Ptr CTimeSpec -> Ptr CTimeSpec
 * -> IO CInt} (JSTG labels verified against {@code ff48.tsv}; the
 * {@code final54.tsv} primary failures are exactly these two rows).
 *
 * <p>Both entries only queue via {@link SafeIoOps#submitNative}: no
 * downcall ever runs on the capability, because a safe foreign call
 * must release the capability for its whole duration and {@code
 * sleep}/{@code nanosleep} are unbounded waits. {@code submitNative}
 * takes ownership of the job even on refusal (death/capacity/no
 * scheduler), invoking {@link SafeIoOps.NativeJob#release()} at settle
 * or refusal; this class therefore never releases a submitted job.
 * Preflight failures before submit release every lease acquired so
 * far and fault the fiber loudly instead.
 *
 * <p>No {@code Fiber} and no Haskell object rides inside a job: the
 * jobs carry only primitive lanes, {@link Addr}s, and the span leases
 * pinning them.
 */
public final class PosixDelayOps {
  private PosixDelayOps() {}

  // Note [Safe sleep/nanosleep ride submitNative]
  // ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  // Pinned {@code System/Posix/Unistd.hsc}: {@code sleep secs} calls
  // {@code c_sleep (fromIntegral secs)} and returns its {@code CUInt}
  // verbatim — POSIX {@code sleep(unsigned int)} answers the unslept
  // seconds left (nonzero only when interrupted) and has no -1 error
  // return, so the sleep job forwards the C return zero-extended and
  // never publishes {@code DeviceErrno}. {@code nanosleep} loops in
  // Haskell: on {@code -1} with {@code EINTR} it peeks the remainder
  // timespec and retries, on any other errno it throws. This leg is
  // therefore exactly ONE downcall: {@code -1} + captured errno
  // (including {@code EINTR}, with {@code rem} filled by the kernel)
  // is an ordinary outcome the Haskell loop owns, never a Java retry
  // and never a structural refusal. A {@code null} remainder (Java
  // null or {@link Addr#nullAddr()}, the C-NULL punning the pinned
  // caller discipline admits) crosses as {@link MemorySegment#NULL};
  // the requested timespec may not be null.
  //
  // {@code struct timespec} is 16 bytes on both pinned LP64 profiles
  // ({@code time_t} int64 + {@code long tv_nsec}; Darwin
  // {@code __darwin_time_t} and glibc {@code __time_t} are both
  // {@code long}), so each pointer argument needs a NATIVE span of at
  // least 16 bytes, leased over its FULL remaining span exactly like
  // the {@code fstatat} stat lane. {@code req} is kernel-read (a
  // read-only span is a legal source, like a write source);
  // {@code rem} is kernel-written on interruption, so a read-only
  // remainder refuses before submit. Overlapping {@code req}/{@code
  // rem} is the C-unspecified case and is passed through verbatim,
  // like every other pinned leg. Bad timespec VALUES (negative
  // {@code tv_sec}, {@code tv_nsec} outside {@code [0, 10^9)}) are the
  // kernel's {@code EINVAL} case (-1 + errno, no structural refusal),
  // exactly like bad flag values on the other safe lanes.
  //
  // Binding is lazy and per symbol through
  // {@link PosixLibcLookup#candidates()} with FFM
  // {@code captureCallState("errno")} on the nanosleep leg (the only
  // leg with an errno channel; {@code sleep} binds its plain C
  // descriptor), exactly like the pinned worker legs
  // in {@link PosixFdOps}/{@link SafeIoOps}. Success preserves the
  // errno cell exactly (C leaves errno unspecified on success);
  // {@code -1} publishes the captured errno (EINVAL when the capture
  // is empty). A missing symbol or a failed downcall is a structural
  // refusal (unchecked exception out of {@code run()}), never
  // a fabricated ordinary error. Roots and cancellation inherit the
  // safe-lane discipline of {@code submitNative}: the job's leases
  // pin their segments across the queue hop and are released at
  // settle, and the lane blocker is UNINTERRUPTIBLE while queued or
  // in flight (a sleep in flight is abandoned only by pool death,
  // never by pretending the kernel call returned).

  /** Bytes in one {@code struct timespec} (both pinned LP64 profiles). */
  static final long TIMESPEC_BYTES = 16L;

  /** Largest value in the unsigned 32-bit lane ({@code CUInt}/{@code unsigned int}). */
  static final long WORD32_MAX = 0xFFFF_FFFFL;

  // ---- sleep ----

  /**
   * Safe {@code sleep(word32Seconds)} leg: queue only, never inline.
   * Returns the {@link SafeIoOps#submitNative} Abi status; on
   * completion {@code w[0]} holds the C return zero-extended (0 on
   * completion, unslept seconds when interrupted), with no errno
   * publish. A seconds lane outside the word32 range faults before
   * any submit.
   */
  public static int sleepSafe(Fiber f, long word32Seconds) {
    if (f == null) {
      throw new NullPointerException("PosixDelayOps fiber");
    }
    SafeIoOps.NativeJob job;
    try {
      job = sleepJob(word32Seconds);
    } catch (IllegalStateException e) {
      return f.fault(e.getMessage());
    }
    return SafeIoOps.submitNative(f, job);
  }

  /**
   * The sleep job (package seam for checks): validates the word32
   * lane, refuses loudly outside it. Carries no lease and no Addr
   * result, so {@code resultAddr()} and {@code release()} keep their
   * defaults.
   */
  static SafeIoOps.NativeJob sleepJob(long word32Seconds) {
    if (word32Seconds < 0L || word32Seconds > WORD32_MAX) {
      throw coldSecondsLane(word32Seconds);
    }
    final int seconds = (int) word32Seconds;
    return () -> {
      int rc = sleepDowncall(seconds);
      return Integer.toUnsignedLong(rc);
    };
  }

  private static IllegalStateException coldSecondsLane(long seconds) {
    return new IllegalStateException(
        "REFUSED: PosixDelayOps sleepSafe seconds " + seconds + " outside the word32 lane");
  }

  // ---- nanosleep ----

  /**
   * Safe {@code nanosleep(req, rem)} leg: queue only, never inline.
   * {@code rem} may be Java null or {@link Addr#nullAddr()} (C NULL);
   * {@code req} must be a NATIVE timespec span. Returns the {@link
   * SafeIoOps#submitNative} Abi status; on completion {@code w[0]}
   * holds 0 (success, errno cell preserved) or -1 with the captured
   * errno in the fiber's device cell (including EINTR, with {@code
   * rem} filled by the kernel for the pinned Haskell retry loop).
   * Structural malformations fault before any submit with every
   * acquired lease released.
   */
  public static int nanosleepSafe(Fiber f, Addr req, Addr rem) {
    if (f == null) {
      throw new NullPointerException("PosixDelayOps fiber");
    }
    SafeIoOps.NativeJob job;
    try {
      job = nanosleepJob(req, rem);
    } catch (IllegalStateException e) {
      return f.fault(e.getMessage());
    }
    return SafeIoOps.submitNative(f, job);
  }

  /**
   * The nanosleep job (package seam for checks): preflights and
   * leases over the pointer arguments before any submit. On refusal
   * every lease acquired so far is released and {@link
   * IllegalStateException} propagates (no job escapes). On success
   * the job owns both leases: {@code release()} drops them at settle
   * or submit refusal, exactly once each (lease release is
   * idempotent).
   */
  static SafeIoOps.NativeJob nanosleepJob(Addr req, Addr rem) {
    NativeOpLease reqLease = null;
    NativeOpLease remLease = null;
    try {
      reqLease = leaseTimespec(req, false, "req");
      remLease = isNullRem(rem) ? null : leaseTimespec(rem, true, "rem");
    } catch (IllegalStateException e) {
      releaseQuietly(reqLease);
      releaseQuietly(remLease);
      throw e;
    }
    final NativeOpLease heldReq = reqLease;
    final NativeOpLease heldRem = remLease;
    final Addr heldReqAddr = req;
    final Addr heldRemAddr = isNullRem(rem) ? null : rem;
    return new SafeIoOps.NativeJob() {
      @Override
      public long run() {
        return nanosleepDowncall(heldReqAddr, heldRemAddr);
      }

      @Override
      public void release() {
        releaseQuietly(heldReq);
        releaseQuietly(heldRem);
      }
    };
  }

  /** True for the C-NULL remainder spellings (Java null, {@code Addr.nullAddr()}). */
  private static boolean isNullRem(Addr rem) {
    return rem == null
        || (rem.profile() == Addr.Profile.PURE && rem.token == 0L);
  }

  /**
   * Preflight + span lease for one timespec argument: non-null
   * NATIVE Addr over at least {@link #TIMESPEC_BYTES} remaining
   * bytes (the full remaining span is leased, the {@code fstatat}
   * discipline); a written span additionally refuses read-only
   * storage. {@link NativeOpLease#acquireSpan} revalidates profile,
   * owner liveness, span, and lifted-cell disjointness under the
   * segment monitor.
   */
  private static NativeOpLease leaseTimespec(Addr a, boolean written, String what) {
    if (a == null) {
      throw coldNullAddr(what);
    }
    if (written && isReadOnlyTarget(a)) {
      throw coldReadOnly(what);
    }
    long span = remainingSpan(a, what);
    if (span < TIMESPEC_BYTES) {
      throw coldShort(what, span);
    }
    return NativeOpLease.acquireSpan(a, span);
  }

  private static boolean isReadOnlyTarget(Addr a) {
    return a.profile() == Addr.Profile.NATIVE
        && a.owner instanceof NativeSegment seg
        && !seg.isClosed()
        && seg.segment().isReadOnly();
  }

  /** Remaining span {@code [offset, segment size)}; cold refusals off-path. */
  private static long remainingSpan(Addr a, String what) {
    if (!(a.owner instanceof NativeSegment seg)) {
      throw coldNotNative(what, a.profile());
    }
    long offset = a.token;
    long size = seg.byteSize();
    if (offset < 0L || Long.compareUnsigned(offset, size) > 0) {
      throw coldSpan(what, offset, size);
    }
    return size - offset;
  }

  private static void releaseQuietly(NativeOpLease lease) {
    if (lease != null) {
      lease.release();
    }
  }

  private static IllegalStateException coldNullAddr(String what) {
    return new IllegalStateException(
        "REFUSED: PosixDelayOps nanosleepSafe with null " + what + " Addr");
  }

  private static IllegalStateException coldReadOnly(String what) {
    return new IllegalStateException(
        "REFUSED: PosixDelayOps nanosleepSafe " + what + " on read-only native storage");
  }

  private static IllegalStateException coldNotNative(String what, Addr.Profile profile) {
    return new IllegalStateException(
        "REFUSED: PosixDelayOps nanosleepSafe " + what
            + " address is not a NATIVE Addr (have " + profile + ")");
  }

  private static IllegalStateException coldSpan(String what, long offset, long size) {
    return new IllegalStateException(
        "REFUSED: PosixDelayOps nanosleepSafe " + what + " offset "
            + Long.toUnsignedString(offset) + " over segment of " + size);
  }

  private static IllegalStateException coldShort(String what, long span) {
    return new IllegalStateException(
        "REFUSED: PosixDelayOps nanosleepSafe " + what + " span " + span
            + " bytes shorter than the required " + TIMESPEC_BYTES + " bytes");
  }

  // ---- FFM worker legs (run on a safe-io worker, never the capability) ----

  private static final java.lang.foreign.MemoryLayout ERRNO_LAYOUT =
      Linker.Option.captureStateLayout();

  /** Carrier-thread-local errno capture segment (one writer, read back inline). */
  private static final ThreadLocal<MemorySegment> DELAY_ERRNO_STATE =
      ThreadLocal.withInitial(() -> java.lang.foreign.Arena.ofAuto().allocate(ERRNO_LAYOUT));

  private static volatile MethodHandle sleepHandle;
  private static volatile MethodHandle nanosleepHandle;

  @SuppressWarnings("restricted")
  private static MethodHandle sleepHandle() {
    MethodHandle h = sleepHandle;
    if (h != null) {
      return h;
    }
    synchronized (PosixDelayOps.class) {
      h = sleepHandle;
      if (h == null) {
        h = bind("sleep", FunctionDescriptor.of(
            ValueLayout.JAVA_INT, ValueLayout.JAVA_INT), false);
        if (h == null) {
          throw coldNoBinding("sleepSafe", "sleep");
        }
        sleepHandle = h;
      }
      return h;
    }
  }

  @SuppressWarnings("restricted")
  private static MethodHandle nanosleepHandle() {
    MethodHandle h = nanosleepHandle;
    if (h != null) {
      return h;
    }
    synchronized (PosixDelayOps.class) {
      h = nanosleepHandle;
      if (h == null) {
        h = bind("nanosleep", FunctionDescriptor.of(
            ValueLayout.JAVA_INT, ValueLayout.ADDRESS, ValueLayout.ADDRESS), true);
        if (h == null) {
          throw coldNoBinding("nanosleepSafe", "nanosleep");
        }
        nanosleepHandle = h;
      }
      return h;
    }
  }

  private static IllegalStateException coldNoBinding(String facade, String symbol) {
    return new IllegalStateException(
        "REFUSED: PosixDelayOps " + facade + " requires a libc " + symbol + " symbol"
            + " (PosixLibcLookup candidates); refusing to guess a provider");
  }

  /**
   * First allowlisted candidate providing {@code symbol} wins; null
   * when unbound. {@code captureErrno} adds the FFM errno capture
   * option (nanosleep only; sleep has no errno channel).
   */
  @SuppressWarnings("restricted")
  private static MethodHandle bind(
      String symbol, FunctionDescriptor descriptor, boolean captureErrno) {
    PosixFdOps.requireNativeProfile();
    for (String candidate : PosixLibcLookup.candidates()) {
      SymbolLookup lookup;
      try {
        lookup = SymbolLookup.libraryLookup(
            candidate, java.lang.foreign.Arena.global());
      } catch (RuntimeException e) {
        continue;
      }
      var found = lookup.find(symbol);
      if (found.isEmpty()) {
        continue;
      }
      try {
        return captureErrno
            ? Linker.nativeLinker().downcallHandle(
                found.get(), descriptor, Linker.Option.captureCallState("errno"))
            : Linker.nativeLinker().downcallHandle(found.get(), descriptor);
      } catch (RuntimeException e) {
        return null;
      }
    }
    return null;
  }

  /**
   * Worker leg of {@link #sleepSafe}: the genuine libc {@code sleep}
   * downcall, answering the C return zero-extended. No errno channel
   * exists on this call (see the Note), so nothing is published.
   */
  @SuppressWarnings("restricted")
  private static int sleepDowncall(int seconds) {
    try {
      return (int) sleepHandle().invokeExact(seconds);
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      throw new IllegalStateException(
          "REFUSED: PosixDelayOps sleepSafe worker interrupted during sleep downcall", e);
    } catch (Throwable e) {
      if (e instanceof IllegalStateException refused
          && refused.getMessage() != null
          && refused.getMessage().startsWith("REFUSED:")) {
        throw refused;
      }
      throw new IllegalStateException(
          "REFUSED: PosixDelayOps sleepSafe downcall failed: " + e, e);
    }
  }

  /**
   * Worker leg of {@link #nanosleepSafe}: one genuine libc {@code
   * nanosleep} downcall through the leased spans. Answers 0 on
   * success (errno cell preserved) or -1 with the captured errno
   * published to the worker thread's device cell (EINVAL when the
   * capture is empty), exactly like the pinned worker legs.
   */
  @SuppressWarnings("restricted")
  private static long nanosleepDowncall(Addr req, Addr rem) {
    MemorySegment reqSlice = timespecSlice(req, false, "req");
    MemorySegment remSlice =
        rem == null ? MemorySegment.NULL : timespecSlice(rem, true, "rem");
    MemorySegment state = DELAY_ERRNO_STATE.get();
    int rc;
    try {
      rc = (int) nanosleepHandle().invokeExact(state, reqSlice, remSlice);
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      throw new IllegalStateException(
          "REFUSED: PosixDelayOps nanosleepSafe worker interrupted during nanosleep downcall", e);
    } catch (Throwable e) {
      if (e instanceof IllegalStateException refused
          && refused.getMessage() != null
          && refused.getMessage().startsWith("REFUSED:")) {
        throw refused;
      }
      throw new IllegalStateException(
          "REFUSED: PosixDelayOps nanosleepSafe downcall failed: " + e, e);
    }
    if (rc == 0) {
      return 0L;
    }
    if (rc == -1) {
      int captured = state.get(ValueLayout.JAVA_INT, 0L);
      DeviceErrno.set(captured != 0 ? captured : DeviceErrno.EINVAL);
      return -1L;
    }
    throw new IllegalStateException(
        "REFUSED: PosixDelayOps nanosleepSafe unexpected C return " + rc);
  }

  /**
   * Bounded timespec slice over a leased span: revalidates owner
   * liveness, span, read-only-ness for a written span, and
   * lifted-cell disjointness on the worker (the lease pins the
   * segment, so these hold; any drift refuses structurally with no
   * syscall).
   */
  @SuppressWarnings("restricted")
  private static MemorySegment timespecSlice(Addr a, boolean written, String what) {
    if (!(a.owner instanceof NativeSegment seg) || seg.isClosed()) {
      throw new IllegalStateException(
          "REFUSED: PosixDelayOps nanosleepSafe " + what + " native Addr owner closed or missing");
    }
    long offset = a.token;
    long size = seg.byteSize();
    if (offset < 0L
        || Long.compareUnsigned(offset, size) > 0
        || TIMESPEC_BYTES > size - offset) {
      throw coldSpan(what, offset, size);
    }
    if (written && seg.segment().isReadOnly()) {
      throw coldReadOnly(what);
    }
    a.refuseIfLiftedIntersect("PosixDelayOps nanosleep " + what, offset, TIMESPEC_BYTES);
    return seg.segment().asSlice(offset, TIMESPEC_BYTES);
  }
}
