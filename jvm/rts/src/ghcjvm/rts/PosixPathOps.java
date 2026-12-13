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
 * Real libc {@code mkdir}/{@code rmdir}/{@code rename}/{@code symlink}
 * legs for the pinned unix-2.8.8.0 rows (slot fs56):
 * {@code System.Posix.Directory.createDirectory} /
 * {@code removeDirectory} ({@code ccall unsafe static},
 * {@code CString -> CMode -> IO CInt} and {@code CString -> IO CInt})
 * and {@code System.Posix.Files.ByteString.c_rename} /
 * {@code c_symlink} ({@code CString -> CString -> IO CInt}). Each leg
 * is one synchronous libc downcall through the pinned JDK FFM API:
 * no JNI, no {@code Unsafe}, no shim.
 *
 * <p>Binding is lazy and per symbol through
 * {@link PosixLibcLookup#candidates()} (explicit {@code libraryLookup}
 * against frozen absolute candidates only, native-access gate via
 * {@link PosixFdOps#requireNativeAccess()}), with
 * {@code captureCallState("errno")} on every downcall. Success (0)
 * preserves the {@link DeviceErrno} cell exactly, like C; -1 publishes
 * the captured errno (EINVAL placeholder when the capture is empty,
 * EINTR on Java interrupt) and returns -1 — the pinned callers wrap
 * these legs in {@code throwErrno...IfMinus1}, which reads exactly
 * that cell.
 *
 * <p>Path rule (the {@code PosixFdOps.pathSlice} discipline): every
 * path is an input NATIVE {@link Addr} holding a NUL-terminated byte
 * string; read-only storage is a legal source. Null, non-NATIVE
 * profiles, closed/missing owners, out-of-span offsets, a missing NUL
 * inside the owner's remaining span, and any lifted-cell intersection
 * over {@code [offset, nul]} refuse loudly BEFORE any downcall, with
 * errno untouched and no filesystem effect. The bounded scan never
 * reads past the owner's span. {@code mode_t} rides the long lane and
 * refuses outside the word16 lane before any downcall (the
 * {@code word16} CMode lane the pinned callers pass).
 */
public final class PosixPathOps {
  private PosixPathOps() {}

  @SuppressWarnings("restricted")
  private static final java.lang.foreign.StructLayout CAPTURE_LAYOUT =
      Linker.Option.captureStateLayout();

  private static volatile MethodHandle mkdirHandle;
  private static volatile MethodHandle rmdirHandle;
  private static volatile MethodHandle renameHandle;
  private static volatile MethodHandle symlinkHandle;

  private static MethodHandle mkdirOp() {
    return handle(mkdirHandle, "mkdir",
        FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.ADDRESS, ValueLayout.JAVA_INT));
  }

  private static MethodHandle rmdirOp() {
    return handle(rmdirHandle, "rmdir",
        FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.ADDRESS));
  }

  private static MethodHandle renameOp() {
    return handle(renameHandle, "rename",
        FunctionDescriptor.of(
            ValueLayout.JAVA_INT, ValueLayout.ADDRESS, ValueLayout.ADDRESS));
  }

  private static MethodHandle symlinkOp() {
    return handle(symlinkHandle, "symlink",
        FunctionDescriptor.of(
            ValueLayout.JAVA_INT, ValueLayout.ADDRESS, ValueLayout.ADDRESS));
  }

  @SuppressWarnings("restricted")
  private static MethodHandle handle(MethodHandle cached, String symbol,
      FunctionDescriptor desc) {
    if (cached != null) {
      return cached;
    }
    synchronized (PosixPathOps.class) {
      // Re-read the per-symbol cache under the lock.
      MethodHandle h = switch (symbol) {
        case "mkdir" -> mkdirHandle;
        case "rmdir" -> rmdirHandle;
        case "rename" -> renameHandle;
        default -> symlinkHandle;
      };
      if (h != null) {
        return h;
      }
      h = bind(symbol, desc);
      if (h == null) {
        throw new IllegalStateException(
            "REFUSED: PosixPathOps." + symbol + " has no libc binding on this JVM");
      }
      switch (symbol) {
        case "mkdir" -> mkdirHandle = h;
        case "rmdir" -> rmdirHandle = h;
        case "rename" -> renameHandle = h;
        default -> symlinkHandle = h;
      }
      return h;
    }
  }

  /** First allowlisted candidate providing {@code symbol} wins; null when unbound. */
  @SuppressWarnings("restricted")
  private static MethodHandle bind(String symbol, FunctionDescriptor desc) {
    PosixFdOps.requireNativeProfile();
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
          return Linker.nativeLinker().downcallHandle(
              found.get(), desc, Linker.Option.captureCallState("errno"));
        } catch (RuntimeException e) {
          return null;
        }
      }
    }
    return null;
  }

  /** True once every family symbol resolves on this JVM (check seam). */
  static boolean allBound() {
    try {
      mkdirOp();
      rmdirOp();
      renameOp();
      symlinkOp();
      return true;
    } catch (IllegalStateException e) {
      return false;
    }
  }

  private static int finish(int rc, MemorySegment state) {
    if (rc == -1) {
      int captured = state.get(ValueLayout.JAVA_INT, 0L);
      DeviceErrno.set(captured != 0 ? captured : DeviceErrno.EINVAL);
    }
    return rc;
  }

  private static int downcall1(String op, MethodHandle h, MemorySegment a) {
    try (var arena = Arena.ofConfined()) {
      @SuppressWarnings("restricted")
      MemorySegment state = arena.allocate(CAPTURE_LAYOUT);
      return finish((int) h.invokeExact(state, a), state);
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      DeviceErrno.set(DeviceErrno.EINTR);
      return -1;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable e) {
      throw new IllegalStateException(
          "REFUSED: PosixPathOps." + op + " downcall failed: " + e, e);
    }
  }

  private static int downcall2(String op, MethodHandle h, MemorySegment a, MemorySegment b) {
    try (var arena = Arena.ofConfined()) {
      @SuppressWarnings("restricted")
      MemorySegment state = arena.allocate(CAPTURE_LAYOUT);
      return finish((int) h.invokeExact(state, a, b), state);
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      DeviceErrno.set(DeviceErrno.EINTR);
      return -1;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable e) {
      throw new IllegalStateException(
          "REFUSED: PosixPathOps." + op + " downcall failed: " + e, e);
    }
  }

  private static int downcallMode(String op, MethodHandle h, MemorySegment a, int mode) {
    try (var arena = Arena.ofConfined()) {
      @SuppressWarnings("restricted")
      MemorySegment state = arena.allocate(CAPTURE_LAYOUT);
      return finish((int) h.invokeExact(state, a, mode), state);
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      DeviceErrno.set(DeviceErrno.EINTR);
      return -1;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable e) {
      throw new IllegalStateException(
          "REFUSED: PosixPathOps." + op + " downcall failed: " + e, e);
    }
  }

  private static int checkedMode(long mode) {
    if (mode < 0 || mode > 65535) {
      throw new IllegalStateException(
          "REFUSED: PosixPathOps mkdir mode " + mode + " outside the word16 lane");
    }
    return (int) mode;
  }

  /**
   * Bounded NUL-terminated input slice; see the class-level path rule.
   * Refuses before any downcall with errno untouched.
   */
  @SuppressWarnings("restricted")
  private static MemorySegment pathSlice(Addr path, String what) {
    if (path == null) {
      throw new IllegalStateException("REFUSED: PosixPathOps " + what + " with null Addr");
    }
    if (path.profile() != Addr.Profile.NATIVE) {
      throw new IllegalStateException(
          "REFUSED: PosixPathOps " + what + " address is not a NATIVE Addr");
    }
    if (!(path.owner instanceof NativeSegment seg) || seg.isClosed()) {
      throw new IllegalStateException(
          "REFUSED: PosixPathOps " + what + " native Addr owner closed or missing");
    }
    long offset = path.token;
    long size = seg.byteSize();
    if (offset < 0L || Long.compareUnsigned(offset, size) > 0) {
      throw new IllegalStateException(
          "REFUSED: PosixPathOps " + what + " span " + Long.toUnsignedString(offset)
              + "+0 over segment of " + size);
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
          "REFUSED: PosixPathOps " + what + " path has no NUL in " + remaining + " bytes");
    }
    path.refuseIfLiftedIntersect("PosixPathOps " + what, offset, len + 1);
    return mem.asSlice(offset, len + 1);
  }

  /** {@code int mkdir(const char* path, mode_t mode)} (unix {@code c_mkdir}). */
  public static int mkdir(Addr path, long mode) {
    int imode = checkedMode(mode);
    MemorySegment cPath = pathSlice(path, "mkdir");
    return downcallMode("mkdir", mkdirOp(), cPath, imode);
  }

  /** {@code int rmdir(const char* path)} (unix {@code c_rmdir}). */
  public static int rmdir(Addr path) {
    MemorySegment cPath = pathSlice(path, "rmdir");
    return downcall1("rmdir", rmdirOp(), cPath);
  }

  /** {@code int rename(const char* oldpath, const char* newpath)} (unix {@code c_rename}). */
  public static int rename(Addr oldpath, Addr newpath) {
    MemorySegment oldSlice = pathSlice(oldpath, "rename oldpath");
    MemorySegment newSlice = pathSlice(newpath, "rename newpath");
    return downcall2("rename", renameOp(), oldSlice, newSlice);
  }

  /** {@code int symlink(const char* target, const char* linkpath)} (unix {@code c_symlink}). */
  public static int symlink(Addr target, Addr linkpath) {
    MemorySegment targetSlice = pathSlice(target, "symlink target");
    MemorySegment linkSlice = pathSlice(linkpath, "symlink linkpath");
    return downcall2("symlink", symlinkOp(), targetSlice, linkSlice);
  }
}
