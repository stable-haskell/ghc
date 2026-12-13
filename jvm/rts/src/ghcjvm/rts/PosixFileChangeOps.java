// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.Arena;
import java.lang.foreign.FunctionDescriptor;
import java.lang.foreign.Linker;
import java.lang.foreign.MemorySegment;
import java.lang.foreign.SymbolLookup;
import java.lang.foreign.ValueLayout;
import java.lang.invoke.MethodHandle;

/**
 * Exact FFM legs for four pinned unix-2.8.8.0 capi unsafe statics
 * (slot times58, plus {@code futimens} slot atsync60):
 * {@code utimes(CString, Ptr CTimeVal) -> CInt},
 * {@code futimes(CInt, Ptr CTimeVal) -> CInt},
 * {@code futimens(CInt, Ptr CTimeSpec) -> CInt} and
 * {@code truncate(CString, COff) -> CInt}. These are the callees behind
 * {@code setFileTimes}/{@code touchFile} (path form),
 * {@code setFdTimesHiRes}/{@code touchFd} (fd form) and
 * {@code setFileSize} in {@code System.Posix.Files{,.ByteString,.PosixString}}
 * ({@code Common.hsc} / {@code Files.hsc}); pinned callers wrap every
 * leg in {@code throwErrno*IfMinus1}, so {@code -1} publishes the
 * captured errno and success preserves the cell.
 *
 * <p>Note [Posix File Change Ops Narrow Family]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * Binding is lazy and per symbol through {@link PosixLibcLookup#candidates()}
 * (explicit {@code libraryLookup} over the frozen candidates only, never
 * {@code defaultLookup} or a bare name) with {@code captureCallState("errno")},
 * on the pinned LP64 Darwin/Linux profiles only; an unbound symbol refuses
 * at its own leg. The {@code times} argument is {@code struct timeval[2]}:
 * two 16-byte {@code {sec i64, usec i64}} records, 32 bytes total, on both
 * profiles ({@code tv_usec} is {@code suseconds_t} = long). Its slice is
 * bounded exactly like {@code PosixFdOps.lutimes}: a Java-null or
 * {@code nullAddr} (pure zero token) times argument crosses as C
 * {@code NULL}, which the C contract defines as "both timestamps to now"
 * (the pinned {@code touchFile}/{@code touchFd} callers pass exactly
 * {@code nullPtr}); any other address must be a live NATIVE span of the
 * full 32 bytes inside its owning segment, else it refuses BEFORE any
 * downcall with errno untouched. {@code truncate}'s length rides the
 * {@code off_t} (int64, LP64) lane verbatim: negative lengths are the
 * kernel's to judge (EINVAL), like C. This class deliberately does not
 * delegate to {@link PosixFdOps} (which owns the separate
 * {@code lutimes}/{@code ftruncate} rows): the family is owned narrowly
 * here so the production foreign table names one owner per pinned label,
 * and {@code lutimes} is not duplicated.
 */
public final class PosixFileChangeOps {
  private PosixFileChangeOps() {}

  /** Bytes in one {@code struct timeval[2]} span (2 x 16B, both profiles). */
  private static final long TIMES_PAIR_BYTES = 32L;

  @SuppressWarnings("restricted")
  private static final java.lang.foreign.StructLayout CAPTURE_LAYOUT =
      Linker.Option.captureStateLayout();

  private static final ThreadLocal<MemorySegment> ERRNO_STATE =
      ThreadLocal.withInitial(() -> Arena.ofAuto().allocate(CAPTURE_LAYOUT));

  private static final int ID_UTIMES = 0;
  private static final int ID_FUTIMES = 1;
  private static final int ID_TRUNCATE = 2;
  private static final int ID_FUTIMENS = 3;

  /** First candidate providing each family symbol wins; handles built once, lazily. */
  private static volatile MethodHandle[] changeHandles;

  @SuppressWarnings("restricted")
  private static MethodHandle[] changeHandles() {
    MethodHandle[] h = changeHandles;
    if (h != null) {
      return h;
    }
    synchronized (PosixFileChangeOps.class) {
      h = changeHandles;
      if (h != null) {
        return h;
      }
      PosixFdOps.requireNativeProfile();
      String[] logical = {"utimes", "futimes", "truncate", "futimens"};
      FunctionDescriptor[] descs = {
        // int utimes(const char*, const struct timeval[2])
        FunctionDescriptor.of(
            ValueLayout.JAVA_INT, ValueLayout.ADDRESS, ValueLayout.ADDRESS),
        // int futimes(int, const struct timeval[2])
        FunctionDescriptor.of(
            ValueLayout.JAVA_INT, ValueLayout.JAVA_INT, ValueLayout.ADDRESS),
        // int truncate(const char*, off_t)
        FunctionDescriptor.of(
            ValueLayout.JAVA_INT, ValueLayout.ADDRESS, ValueLayout.JAVA_LONG),
        // int futimens(int, const struct timespec[2])
        FunctionDescriptor.of(
            ValueLayout.JAVA_INT, ValueLayout.JAVA_INT, ValueLayout.ADDRESS),
      };
      Linker.Option capture = Linker.Option.captureCallState("errno");
      h = new MethodHandle[logical.length];
      for (int i = 0; i < logical.length; i++) {
        for (String candidate : PosixLibcLookup.candidates()) {
          SymbolLookup lookup;
          try {
            lookup = SymbolLookup.libraryLookup(candidate, Arena.global());
          } catch (RuntimeException e) {
            continue;
          }
          var found = lookup.find(logical[i]);
          if (found.isPresent()) {
            try {
              h[i] = Linker.nativeLinker().downcallHandle(found.get(), descs[i], capture);
            } catch (RuntimeException e) {
              h[i] = null;
            }
            break;
          }
        }
      }
      changeHandles = h;
      return h;
    }
  }

  private static MethodHandle changeOp(int index, String facade) {
    MethodHandle h = changeHandles()[index];
    if (h == null) {
      throw new IllegalStateException(
          "REFUSED: PosixFileChangeOps." + facade + " has no libc " + facade
              + " binding on this JVM");
    }
    return h;
  }

  /** True when every family symbol is bound on this JVM. */
  public static boolean allBound() {
    for (MethodHandle handle : changeHandles()) {
      if (handle == null) {
        return false;
      }
    }
    return true;
  }

  /**
   * Bounded NUL-terminated path slice over a NATIVE {@link Addr}: the scan
   * stops at the first NUL inside the owner's remaining span and refuses
   * (loudly, before any downcall) a null/non-NATIVE/closed address, an
   * offset outside the segment, a span with no NUL, or a span intersecting
   * a registered lifted cell. Input direction only.
   */
  @SuppressWarnings("restricted")
  private static MemorySegment pathSlice(Addr path, String what) {
    if (path == null) {
      throw new IllegalStateException(
          "REFUSED: PosixFileChangeOps." + what + " with null Addr");
    }
    if (path.profile() != Addr.Profile.NATIVE) {
      throw new IllegalStateException(
          "REFUSED: PosixFileChangeOps." + what + " address is not a NATIVE Addr");
    }
    if (!(path.owner instanceof NativeSegment seg) || seg.isClosed()) {
      throw new IllegalStateException(
          "REFUSED: PosixFileChangeOps." + what + " native Addr owner closed or missing");
    }
    long offset = path.token;
    long size = seg.byteSize();
    if (offset < 0L || Long.compareUnsigned(offset, size) > 0) {
      throw new IllegalStateException(
          "REFUSED: PosixFileChangeOps." + what + " span +" + offset
              + " over segment of " + size);
    }
    MemorySegment mem = seg.segment();
    long remaining = size - offset;
    long len = -1L;
    for (long i = 0L; i < remaining; i++) {
      if (mem.get(ValueLayout.JAVA_BYTE, offset + i) == 0) {
        len = i;
        break;
      }
    }
    if (len < 0L) {
      throw new IllegalStateException(
          "REFUSED: PosixFileChangeOps." + what + " path has no NUL in "
              + remaining + " bytes");
    }
    path.refuseIfLiftedIntersect("PosixFileChangeOps " + what, offset, len + 1);
    return mem.asSlice(offset, len + 1);
  }

  /**
   * The bounded {@code timeval[2]} input slice: C {@code NULL} for a
   * Java-null or {@code nullAddr} times (both timestamps to now), else the
   * full 32-byte span of a live NATIVE address. Short, non-NATIVE, closed
   * or lifted-intersecting spans refuse before any downcall.
   */
  private static MemorySegment timesSliceOrNull(Addr times, String what) {
    if (times == null || (times.profile() == Addr.Profile.PURE && times.token == 0L)) {
      return MemorySegment.NULL;
    }
    if (times.profile() != Addr.Profile.NATIVE) {
      throw new IllegalStateException(
          "REFUSED: PosixFileChangeOps." + what + " times address is not a NATIVE Addr");
    }
    if (!(times.owner instanceof NativeSegment seg) || seg.isClosed()) {
      throw new IllegalStateException(
          "REFUSED: PosixFileChangeOps." + what + " times native Addr owner closed or missing");
    }
    long offset = times.token;
    long size = seg.byteSize();
    if (offset < 0L
        || Long.compareUnsigned(offset, size) > 0
        || Long.compareUnsigned(TIMES_PAIR_BYTES, size - offset) > 0) {
      throw new IllegalStateException(
          "REFUSED: PosixFileChangeOps." + what + " times span "
              + Long.toUnsignedString(offset) + "+" + TIMES_PAIR_BYTES
              + " over segment of " + size);
    }
    times.refuseIfLiftedIntersect(
        "PosixFileChangeOps " + what, offset, TIMES_PAIR_BYTES);
    return seg.segment().asSlice(offset, TIMES_PAIR_BYTES);
  }

  /** The {@code -1} errno distinction shared by all family legs (see the Note). */
  private static int checkedResult(int rc, MemorySegment state) {
    if (rc == -1) {
      int captured = state.get(ValueLayout.JAVA_INT, 0L);
      DeviceErrno.set(captured != 0 ? captured : DeviceErrno.EINVAL);
      return -1;
    }
    return rc;
  }

  private static IllegalStateException failed(String facade, Throwable cause) {
    return new IllegalStateException(
        "PosixFileChangeOps downcall failed: " + facade + ": " + cause, cause);
  }

  /**
   * {@code int utimes(const char* path, const struct timeval times[2])}:
   * sets access/modification times following symlinks, like C.
   * {@code times} may be NULL (both now). Success preserves errno;
   * {@code -1} publishes the captured errno.
   */
  @SuppressWarnings("restricted")
  public static int utimes(Addr path, Addr times) {
    MallocOps.flushCStdioIfNeeded();
    MethodHandle h = changeOp(ID_UTIMES, "utimes");
    MemorySegment cPath = pathSlice(path, "utimes");
    MemorySegment cTimes = timesSliceOrNull(times, "utimes");
    MemorySegment state = ERRNO_STATE.get();
    try {
      int rc = (int) h.invokeExact(state, cPath, cTimes);
      return checkedResult(rc, state);
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      DeviceErrno.set(DeviceErrno.EINTR);
      return -1;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw failed("utimes", t);
    }
  }

  /**
   * {@code int futimes(int fd, const struct timeval times[2])}: the
   * descriptor form of {@link #utimes} ({@code touchFd} /
   * {@code setFdTimesHiRes}). The fd rides the long lane and must fit the
   * int32 C lane; {@code times} may be NULL (both now).
   */
  @SuppressWarnings("restricted")
  public static int futimes(long fd, Addr times) {
    MallocOps.flushCStdioIfNeeded();
    MethodHandle h = changeOp(ID_FUTIMES, "futimes");
    if (fd != (int) fd) {
      throw new IllegalStateException(
          "REFUSED: PosixFileChangeOps.futimes fd " + fd + " outside the int32 lane");
    }
    MemorySegment cTimes = timesSliceOrNull(times, "futimes");
    MemorySegment state = ERRNO_STATE.get();
    try {
      int rc = (int) h.invokeExact(state, (int) fd, cTimes);
      return checkedResult(rc, state);
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      DeviceErrno.set(DeviceErrno.EINTR);
      return -1;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw failed("futimes", t);
    }
  }

  /**
   * {@code int futimens(int fd, const struct timespec times[2])}
   * ({@code setFdTimesHiRes} hi-res fd leg): the descriptor form of
   * {@code utimensat} at nanosecond precision. {@code struct timespec[2]}
   * is two 16-byte {@code {sec i64, nsec i64}} records (32 bytes total,
   * LP64 both profiles), so the bounded slice matches
   * {@code timeval[2]} in size; {@code times} may be NULL (both now).
   * The fd rides the long lane and must fit the int32 C lane. Success
   * preserves errno; {@code -1} publishes the captured errno.
   */
  @SuppressWarnings("restricted")
  public static int futimens(long fd, Addr times) {
    MallocOps.flushCStdioIfNeeded();
    MethodHandle h = changeOp(ID_FUTIMENS, "futimens");
    if (fd != (int) fd) {
      throw new IllegalStateException(
          "REFUSED: PosixFileChangeOps.futimens fd " + fd + " outside the int32 lane");
    }
    MemorySegment cTimes = timesSliceOrNull(times, "futimens");
    MemorySegment state = ERRNO_STATE.get();
    try {
      int rc = (int) h.invokeExact(state, (int) fd, cTimes);
      return checkedResult(rc, state);
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      DeviceErrno.set(DeviceErrno.EINTR);
      return -1;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw failed("futimens", t);
    }
  }

  /**
   * {@code int truncate(const char* path, off_t length)} ({@code setFileSize}):
   * extends with zeros or cuts back to exactly {@code length} bytes,
   * following symlinks, like C. Negative lengths ride through to the
   * kernel (EINVAL). Success preserves errno; {@code -1} publishes the
   * captured errno.
   */
  @SuppressWarnings("restricted")
  public static int truncate(Addr path, long length) {
    MallocOps.flushCStdioIfNeeded();
    MethodHandle h = changeOp(ID_TRUNCATE, "truncate");
    MemorySegment cPath = pathSlice(path, "truncate");
    MemorySegment state = ERRNO_STATE.get();
    try {
      int rc = (int) h.invokeExact(state, cPath, length);
      return checkedResult(rc, state);
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      DeviceErrno.set(DeviceErrno.EINTR);
      return -1;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw failed("truncate", t);
    }
  }
}
