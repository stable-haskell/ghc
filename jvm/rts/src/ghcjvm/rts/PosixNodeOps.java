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
 * Real libc {@code mknod} leg for the pinned unix-2.8.8.0 rows
 * {@code c_mknod} in {@code System.Posix.Files},
 * {@code System.Posix.Files.PosixString} and
 * {@code System.Posix.Files.ByteString}:
 * {@code foreign import capi unsafe "HsUnix.h mknod"
 * c_mknod :: CString -> CMode -> CDev -> IO CInt}, wrapped by each
 * pinned caller in {@code throwErrnoPathIfMinus1_ "createDevice"}.
 * Pinned JSTG operands are {@code [addr, word16, int32]} behind the
 * state token, result rep {@code [int32]}; the caller-owned CString
 * rides the address-variable lane, {@code mode_t} the word16 long
 * lane and {@code dev_t} the int32 long lane.
 *
 * <p>One synchronous libc downcall through the pinned JDK FFM API:
 * no JNI, no {@code Unsafe}, no shim, and no fabricated success —
 * the returned value is the kernel's. Binding is lazy through
 * {@link PosixLibcLookup#candidates()} (native-access gate via
 * {@link PosixFdOps#requireNativeAccess()}) with
 * {@code captureCallState("errno")} on the downcall. A -1 result
 * publishes the captured errno (EINVAL placeholder when the capture
 * is empty, EINTR on Java interrupt) and returns -1, which is
 * exactly the cell the pinned {@code throwErrno...IfMinus1_}
 * callers read; success (0) preserves the {@link DeviceErrno} cell
 * exactly, like C.
 *
 * <p>Path rule: none in Java. The caller-owned path bytes are handed
 * to libc verbatim — no lexical normalization, no realpath, no
 * temporary-directory whitelist — so relative paths resolve against
 * the process working directory and {@code ..} or symlinked parents
 * behave exactly as in C. Confinement of generated programs is the
 * driver's OS sandbox around the whole program, not a per-call Java
 * path policy here.
 *
 * <p>Device refusal (fail closed BEFORE any downcall, errno untouched,
 * no filesystem effect): this leg never creates a device node.
 * Creating character/block devices requires privilege the sandboxed
 * generated program does not have, so only a FIFO ({@code S_IFIFO})
 * with {@code dev == 0} may reach the downcall. Character/block
 * devices, regular files and every other type, a nonzero device
 * number, a mode outside the word16 lane, and every bad span (null
 * or non-NATIVE address, closed owner, unterminated path, lifted-cell
 * intersection) refuse loudly with {@link IllegalStateException}
 * before any filesystem effect.
 *
 * <p>ABI on the pinned profiles (Darwin and Linux): {@code mode_t}
 * and the admitted {@code dev} (always 0) fit the 32-bit FFM lane
 * exactly — the word16/int32 JSTG lanes are range-checked as
 * {@code long} before narrowing, so no live value is truncated and
 * {@code S_IFIFO}/{@code ENOENT}/{@code EEXIST} carry the same
 * numeric values on both profiles.
 */
public final class PosixNodeOps {
  private PosixNodeOps() {}

  /** {@code S_IFMT}: file-type mask of {@code mode_t}. */
  private static final long S_IFMT = 0170000L;
  /** {@code S_IFIFO}: the only file type this leg may create. */
  private static final long S_IFIFO = 0010000L;

  @SuppressWarnings("restricted")
  private static final java.lang.foreign.StructLayout CAPTURE_LAYOUT =
      Linker.Option.captureStateLayout();

  private static volatile MethodHandle mknodHandle;

  @SuppressWarnings("restricted")
  private static MethodHandle mknodOp() {
    MethodHandle h = mknodHandle;
    if (h == null) {
      synchronized (PosixNodeOps.class) {
        h = mknodHandle;
        if (h == null) {
          h = bind("mknod",
              FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.ADDRESS,
                  ValueLayout.JAVA_INT, ValueLayout.JAVA_INT));
          mknodHandle = h;
        }
      }
    }
    if (h == null) {
      throw new IllegalStateException(
          "REFUSED: PosixNodeOps.mknod has no libc mknod binding on this JVM");
    }
    return h;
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
          return Linker.nativeLinker().downcallHandle(found.get(), desc,
              Linker.Option.captureCallState("errno"));
        } catch (RuntimeException e) {
          return null;
        }
      }
    }
    return null;
  }

  /**
   * {@code int mknod(const char* path, mode_t mode, dev_t dev)}
   * restricted to a FIFO with {@code dev == 0} as described above;
   * the path is passed to libc verbatim. Returns the kernel result
   * verbatim: 0 on success (errno cell preserved), -1 with the
   * captured errno published otherwise.
   */
  @SuppressWarnings("restricted")
  public static int mknod(Addr path, long mode, long dev) {
    int imode = checkedMode(mode);
    int idev = checkedDev(dev);
    MemorySegment cPath = pathSlice(path);
    MethodHandle h = mknodOp();
    try (var arena = Arena.ofConfined()) {
      MemorySegment state = arena.allocate(CAPTURE_LAYOUT);
      int rc = (int) h.invokeExact(state, cPath, imode, idev);
      if (rc == -1) {
        int captured = state.get(ValueLayout.JAVA_INT, 0L);
        DeviceErrno.set(captured != 0 ? captured : DeviceErrno.EINVAL);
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
          "REFUSED: PosixNodeOps.mknod downcall failed: " + e, e);
    }
  }

  private static int checkedMode(long mode) {
    if (mode < 0 || mode > 65535) {
      throw new IllegalStateException(
          "REFUSED: PosixNodeOps.mknod mode " + mode + " outside the word16 lane");
    }
    if ((mode & S_IFMT) != S_IFIFO) {
      throw new IllegalStateException(
          "REFUSED: PosixNodeOps.mknod mode " + mode
              + " is not S_IFIFO; this leg never creates devices or other node types");
    }
    return (int) mode;
  }

  private static int checkedDev(long dev) {
    if (dev != 0L) {
      throw new IllegalStateException(
          "REFUSED: PosixNodeOps.mknod dev " + dev
              + " is nonzero; only FIFOs (dev 0) may be created");
    }
    return 0;
  }

  /** NUL-terminated native path slice; refuses before any downcall. */
  @SuppressWarnings("restricted")
  private static MemorySegment pathSlice(Addr path) {
    if (path == null) {
      throw new IllegalStateException("REFUSED: PosixNodeOps.mknod with null Addr");
    }
    if (path.profile() != Addr.Profile.NATIVE) {
      throw new IllegalStateException(
          "REFUSED: PosixNodeOps.mknod address is not a NATIVE Addr");
    }
    if (!(path.owner instanceof NativeSegment seg) || seg.isClosed()) {
      throw new IllegalStateException(
          "REFUSED: PosixNodeOps.mknod native Addr owner closed or missing");
    }
    long offset = path.token;
    long size = seg.byteSize();
    if (offset < 0L || Long.compareUnsigned(offset, size) > 0) {
      throw new IllegalStateException(
          "REFUSED: PosixNodeOps.mknod span " + Long.toUnsignedString(offset)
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
          "REFUSED: PosixNodeOps.mknod path has no NUL in " + remaining + " bytes");
    }
    path.refuseIfLiftedIntersect("PosixNodeOps mknod", offset, len + 1);
    return mem.asSlice(offset, len + 1);
  }
}
