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
 * Exact libc {@code shm_open}/{@code shm_unlink} legs for the pinned
 * unix-2.8.8.0 {@code ccall unsafe} rows (slot shm60):
 * {@code System.Posix.SharedMem} declares
 * {@code shm_open :: CString -> CInt -> CMode -> IO CInt} and
 * {@code shm_unlink :: CString -> IO CInt}; the pinned callers wrap
 * both in {@code throwErrnoIfMinus1} (and {@code Fd} around the
 * open result), so -1 is the only error sentinel and a non-negative
 * fd is a genuine success value that can never collide with it.
 *
 * <p>Note [Posix Shm Ops Narrow Family]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * Binding is lazy and per symbol through
 * {@link PosixLibcLookup#candidates()} (explicit {@code libraryLookup}
 * against frozen candidates only, native-access gate via
 * {@link PosixFdOps#requireNativeAccess()}) with
 * {@code captureCallState("errno")} on every downcall, on the pinned
 * LP64 Darwin/Linux profiles only; an unbound symbol or an unpinned
 * profile refuses loudly at its own leg. Success (fd &gt;= 0 for open,
 * 0 for unlink) preserves the {@link DeviceErrno} cell exactly, like
 * C; -1 publishes the captured errno (EINVAL placeholder when the
 * capture is empty, EINTR on Java interrupt with the flag restored)
 * and returns -1.
 *
 * <p>Name rule (POSIX portable shared-memory name): the input is a
 * bounded NUL-terminated byte string in an open NATIVE {@link Addr}
 * (the {@link PosixPathOps} path-slice discipline; read-only storage
 * is a legal source since neither leg writes through the name). The
 * portable form is exactly one leading {@code /} followed by a
 * 1..255-byte component containing no further {@code /}, no control
 * bytes, and neither {@code .} nor {@code ..}; a name outside that
 * form answers -1/EINVAL here, BEFORE any downcall, so a malformed
 * name can neither probe nor create a host shared-memory object.
 * Null, non-NATIVE (including pure) addresses, closed/missing
 * owners, out-of-span offsets, a missing NUL inside the remaining
 * span, and lifted intersections refuse loudly (REFUSED) before any
 * downcall with errno untouched: those are carrier faults, not
 * C-level errors. {@code mode} rides the long lane and refuses
 * outside the word16 lane before any downcall (the pinned
 * word16 {@code CMode} lane); {@code oflag} is passed verbatim, so
 * O_CREAT/O_TRUNC/O_EXCL semantics stay the kernel's, exactly as
 * the pinned callers' {@code throwErrnoIfMinus1} expects.
 */
public final class PosixShmOps {
  private PosixShmOps() {}

  /** The pinned profile names returned by {@link #profileFor}. */
  static final String DARWIN64 = "darwin64";
  static final String LINUX64 = "linux64";

  /**
   * The pinned LP64 profile for an explicit {@code os.name}/
   * {@code os.arch} probe: {@code darwin64} on Darwin, {@code linux64}
   * on Linux, refusal elsewhere (including null probes and non-LP64
   * arches). Package seam for hermetic checks.
   */
  static String profileFor(String os, String arch) {
    if (os == null || arch == null) {
      throw new IllegalStateException(
          "REFUSED: PosixShmOps has no pinned profile for null os/arch");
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
        "REFUSED: PosixShmOps has no pinned LP64 profile for os.name="
            + os + " os.arch=" + arch);
  }

  /** The pinned profile for this JVM; refuses loudly elsewhere. */
  static String profile() {
    return profileFor(
        System.getProperty("os.name", ""), System.getProperty("os.arch", ""));
  }

  @SuppressWarnings("restricted")
  private static final java.lang.foreign.StructLayout CAPTURE_LAYOUT =
      Linker.Option.captureStateLayout();

  private static volatile MethodHandle shmOpenHandle;
  private static volatile MethodHandle shmUnlinkHandle;

  private static MethodHandle shmOpenOp() {
    return handle(true, "shm_open", FunctionDescriptor.of(
        ValueLayout.JAVA_INT, ValueLayout.ADDRESS,
        ValueLayout.JAVA_INT, ValueLayout.JAVA_INT));
  }

  private static MethodHandle shmUnlinkOp() {
    return handle(false, "shm_unlink", FunctionDescriptor.of(
        ValueLayout.JAVA_INT, ValueLayout.ADDRESS));
  }

  @SuppressWarnings("restricted")
  private static MethodHandle handle(boolean open, String symbol,
                                     FunctionDescriptor desc) {
    MethodHandle cached = open ? shmOpenHandle : shmUnlinkHandle;
    if (cached != null) {
      return cached;
    }
    synchronized (PosixShmOps.class) {
      cached = open ? shmOpenHandle : shmUnlinkHandle;
      if (cached != null) {
        return cached;
      }
      profile();
      PosixFdOps.requireNativeProfile();
      MethodHandle h = null;
      for (String candidate : PosixLibcLookup.candidates()) {
        SymbolLookup lookup;
        try {
          lookup = SymbolLookup.libraryLookup(candidate, Arena.global());
        } catch (RuntimeException e) {
          continue;
        }
        var found = lookup.find(symbol);
        if (found.isPresent()) {
          try {
            h = Linker.nativeLinker().downcallHandle(
                found.get(), desc, Linker.Option.captureCallState("errno"));
          } catch (RuntimeException e) {
            h = null;
          }
          break;
        }
      }
      if (h == null) {
        throw new IllegalStateException(
            "REFUSED: PosixShmOps." + symbol + " has no libc "
                + symbol + " binding on this JVM");
      }
      if (open) {
        shmOpenHandle = h;
      } else {
        shmUnlinkHandle = h;
      }
      return h;
    }
  }

  /** True once every family symbol resolves on this JVM (check seam). */
  static boolean allBound() {
    try {
      shmOpenOp();
      shmUnlinkOp();
      return true;
    } catch (IllegalStateException e) {
      return false;
    }
  }

  /**
   * Pure portable-name predicate over the bounded slice
   * {@code [off, off+len)}: one leading slash, a 1..255-byte
   * component with no further slash and no control or DEL bytes,
   * and neither {@code "."} nor {@code ".."}. No syscall, no state.
   */
  static boolean isPortableName(MemorySegment mem, long off, long len) {
    if (len < 2L || len > 256L) {
      return false;
    }
    if (mem.get(ValueLayout.JAVA_BYTE, off) != (byte) '/') {
      return false;
    }
    for (long i = 1L; i < len; i++) {
      byte ch = mem.get(ValueLayout.JAVA_BYTE, off + i);
      // Unsigned comparison: Java bytes >= 0x80 are negative signed,
      // so a signed `ch < 0x20` would misclassify every high byte
      // (e.g. UTF-8 lead bytes) as a control byte.
      if (ch == (byte) '/' || (ch & 0xff) < 0x20 || ch == 0x7f) {
        return false;
      }
    }
    if (len == 2L && mem.get(ValueLayout.JAVA_BYTE, off + 1L) == (byte) '.') {
      return false;
    }
    return !(len == 3L
        && mem.get(ValueLayout.JAVA_BYTE, off + 1L) == (byte) '.'
        && mem.get(ValueLayout.JAVA_BYTE, off + 2L) == (byte) '.');
  }

  /** Bounded NUL-terminated name slice; REFUSED before any downcall. */
  private static MemorySegment nameSlice(Addr name, String what) {
    if (name == null) {
      throw new IllegalStateException(
          "REFUSED: PosixShmOps " + what + " with null Addr");
    }
    if (name.profile() != Addr.Profile.NATIVE) {
      throw new IllegalStateException(
          "REFUSED: PosixShmOps " + what + " address is not a NATIVE Addr");
    }
    if (!(name.owner instanceof NativeSegment seg) || seg.isClosed()) {
      throw new IllegalStateException(
          "REFUSED: PosixShmOps " + what + " native Addr owner closed or missing");
    }
    long offset = name.token;
    long size = seg.byteSize();
    if (offset < 0L || Long.compareUnsigned(offset, size) > 0) {
      throw new IllegalStateException(
          "REFUSED: PosixShmOps " + what + " span "
              + Long.toUnsignedString(offset) + "+0 over segment of " + size);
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
          "REFUSED: PosixShmOps " + what + " name has no NUL in "
              + remaining + " bytes");
    }
    name.refuseIfLiftedIntersect("PosixShmOps " + what, offset, len + 1);
    return mem.asSlice(offset, len + 1);
  }

  private static int checkedMode(long mode) {
    if (mode < 0 || mode > 65535) {
      throw new IllegalStateException(
          "REFUSED: PosixShmOps shm_open mode " + mode
              + " outside the word16 lane");
    }
    return (int) mode;
  }

  private static int finish(int rc, MemorySegment state) {
    if (rc == -1) {
      int captured = state.get(ValueLayout.JAVA_INT, 0L);
      DeviceErrno.set(captured != 0 ? captured : DeviceErrno.EINVAL);
    }
    return rc;
  }

  /**
   * {@code int shm_open(const char* name, int oflag, mode_t mode)}
   * (pinned {@code shm_open[]}): the new fd on success (errno cell
   * preserved), or -1 with the captured errno published (EINVAL for
   * a malformed portable name, refused before any downcall).
   */
  public static int shm_open(Addr name, int oflag, long mode) {
    int imode = checkedMode(mode);
    MemorySegment cName = nameSlice(name, "shm_open");
    if (!isPortableName(cName, 0L, cName.byteSize() - 1L)) {
      DeviceErrno.set(DeviceErrno.EINVAL);
      return -1;
    }
    try (var arena = Arena.ofConfined()) {
      @SuppressWarnings("restricted")
      MemorySegment state = arena.allocate(CAPTURE_LAYOUT);
      int rc = (int) shmOpenOp().invokeExact(state, cName, oflag, imode);
      return finish(rc, state);
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      DeviceErrno.set(DeviceErrno.EINTR);
      return -1;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable e) {
      throw new IllegalStateException(
          "REFUSED: PosixShmOps.shm_open downcall failed: " + e, e);
    }
  }

  /**
   * {@code int shm_unlink(const char* name)} (pinned
   * {@code shm_unlink[]}): 0 on success (errno cell preserved), or
   * -1 with the captured errno published (EINVAL for a malformed
   * portable name, refused before any downcall).
   */
  public static int shm_unlink(Addr name) {
    MemorySegment cName = nameSlice(name, "shm_unlink");
    if (!isPortableName(cName, 0L, cName.byteSize() - 1L)) {
      DeviceErrno.set(DeviceErrno.EINVAL);
      return -1;
    }
    try (var arena = Arena.ofConfined()) {
      @SuppressWarnings("restricted")
      MemorySegment state = arena.allocate(CAPTURE_LAYOUT);
      int rc = (int) shmUnlinkOp().invokeExact(state, cName);
      return finish(rc, state);
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      DeviceErrno.set(DeviceErrno.EINTR);
      return -1;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable e) {
      throw new IllegalStateException(
          "REFUSED: PosixShmOps.shm_unlink downcall failed: " + e, e);
    }
  }
}
