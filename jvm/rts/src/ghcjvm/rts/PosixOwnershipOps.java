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
 * Exact FFM legs for four pinned unix-2.8.8.0 ccall unsafe statics
 * (slot pathmut59): {@code chown(CString, CUid, CGid) -> CInt},
 * {@code lchown(CString, CUid, CGid) -> CInt},
 * {@code fchown(CInt, CUid, CGid) -> CInt} and
 * {@code fchmod(CInt, CMode) -> CInt} ({@code System.Posix.Files{,.ByteString,
 * .PosixString,.Common}}: {@code setOwnerAndGroup},
 * {@code setSymbolicLinkOwnerAndGroup}, {@code setFdOwnerAndGroup},
 * {@code setFdMode}); pinned callers wrap every leg in
 * {@code throwErrno*IfMinus1}, so {@code -1} publishes the captured
 * errno and success preserves the cell.
 *
 * <p>Note [Posix Ownership Ops Family]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * Binding is lazy and per symbol through {@link PosixLibcLookup#candidates()}
 * (explicit {@code libraryLookup} over the frozen candidates only, never
 * {@code defaultLookup} or a bare name) with {@code captureCallState("errno")},
 * on the pinned LP64 Darwin/Linux profiles only; an unbound symbol refuses
 * at its own leg. Physical lanes are the pinned JSTG reps: fd/result are
 * {@code int32}, uid/gid are {@code word32} ({@code CUid}/{@code CGid} =
 * {@code uid_t}/{@code gid_t}), and mode is {@code word16} ({@code CMode},
 * as the pinned {@code chmod}/{@code mkdir} rows already ride). Each lane
 * is bounds-checked before the downcall: the fd must fit the int32 C lane,
 * uid/gid must fit the unsigned 32-bit lane (the all-ones value is the
 * C {@code (uid_t)-1} no-change sentinel and rides verbatim), and the mode
 * must fit the pinned word16 lane. {@code chown} follows symlinks and
 * {@code lchown} does not, exactly like C; no Java-side path resolution
 * happens here. The path is the bounded NUL-terminated slice discipline
 * of {@link PosixFileChangeOps}: a live NATIVE span only, refusing a
 * null, non-NATIVE, closed, unterminated or lifted-intersecting span
 * before any downcall with errno untouched. Negative descriptors and
 * missing paths are the kernel's to judge (EBADF/ENOENT), like C.
 */
public final class PosixOwnershipOps {
  private PosixOwnershipOps() {}

  @SuppressWarnings("restricted")
  private static final java.lang.foreign.StructLayout CAPTURE_LAYOUT =
      Linker.Option.captureStateLayout();

  private static final ThreadLocal<MemorySegment> ERRNO_STATE =
      ThreadLocal.withInitial(() -> Arena.ofAuto().allocate(CAPTURE_LAYOUT));

  private static final int ID_CHOWN = 0;
  private static final int ID_LCHOWN = 1;
  private static final int ID_FCHOWN = 2;
  private static final int ID_FCHMOD = 3;

  /** First candidate providing each family symbol wins; handles built once, lazily. */
  private static volatile MethodHandle[] ownershipHandles;

  @SuppressWarnings("restricted")
  private static MethodHandle[] ownershipHandles() {
    MethodHandle[] h = ownershipHandles;
    if (h != null) {
      return h;
    }
    synchronized (PosixOwnershipOps.class) {
      h = ownershipHandles;
      if (h != null) {
        return h;
      }
      PosixFdOps.requireNativeProfile();
      String[] logical = {"chown", "lchown", "fchown", "fchmod"};
      FunctionDescriptor[] descs = {
        // int chown(const char*, uid_t, gid_t)
        FunctionDescriptor.of(
            ValueLayout.JAVA_INT, ValueLayout.ADDRESS,
            ValueLayout.JAVA_INT, ValueLayout.JAVA_INT),
        // int lchown(const char*, uid_t, gid_t)
        FunctionDescriptor.of(
            ValueLayout.JAVA_INT, ValueLayout.ADDRESS,
            ValueLayout.JAVA_INT, ValueLayout.JAVA_INT),
        // int fchown(int, uid_t, gid_t)
        FunctionDescriptor.of(
            ValueLayout.JAVA_INT, ValueLayout.JAVA_INT,
            ValueLayout.JAVA_INT, ValueLayout.JAVA_INT),
        // int fchmod(int, mode_t)
        FunctionDescriptor.of(
            ValueLayout.JAVA_INT, ValueLayout.JAVA_INT,
            ValueLayout.JAVA_INT),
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
      ownershipHandles = h;
      return h;
    }
  }

  private static MethodHandle ownershipOp(int index, String facade) {
    MethodHandle h = ownershipHandles()[index];
    if (h == null) {
      throw new IllegalStateException(
          "REFUSED: PosixOwnershipOps." + facade + " has no libc " + facade
              + " binding on this JVM");
    }
    return h;
  }

  /** True when every family symbol is bound on this JVM. */
  public static boolean allBound() {
    for (MethodHandle handle : ownershipHandles()) {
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
          "REFUSED: PosixOwnershipOps." + what + " with null Addr");
    }
    if (path.profile() != Addr.Profile.NATIVE) {
      throw new IllegalStateException(
          "REFUSED: PosixOwnershipOps." + what + " address is not a NATIVE Addr");
    }
    if (!(path.owner instanceof NativeSegment seg) || seg.isClosed()) {
      throw new IllegalStateException(
          "REFUSED: PosixOwnershipOps." + what + " native Addr owner closed or missing");
    }
    long offset = path.token;
    long size = seg.byteSize();
    if (offset < 0L || Long.compareUnsigned(offset, size) > 0) {
      throw new IllegalStateException(
          "REFUSED: PosixOwnershipOps." + what + " span +" + offset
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
          "REFUSED: PosixOwnershipOps." + what + " path has no NUL in "
              + remaining + " bytes");
    }
    path.refuseIfLiftedIntersect("PosixOwnershipOps " + what, offset, len + 1);
    return mem.asSlice(offset, len + 1);
  }

  /** The fd rides the long lane and must fit the int32 C lane. */
  private static int checkedFd(long fd, String what) {
    if (fd != (int) fd) {
      throw new IllegalStateException(
          "REFUSED: PosixOwnershipOps." + what + " fd " + fd
              + " outside the int32 lane");
    }
    return (int) fd;
  }

  /**
   * A uid/gid rides the long lane zero-extended from its word32 physical
   * rep; values outside the unsigned 32-bit lane refuse before any
   * downcall. The all-ones word32 value (C {@code (uid_t)-1}, "no change")
   * passes verbatim as the int32 bit pattern of the C lane.
   */
  private static int checkedId(long id, String what, String lane) {
    if (id < 0L || id > 0xFFFF_FFFFL) {
      throw new IllegalStateException(
          "REFUSED: PosixOwnershipOps." + what + " " + lane + " " + id
              + " outside the word32 lane");
    }
    return (int) id;
  }

  /** The mode rides the long lane from its pinned word16 physical rep. */
  private static int checkedMode(long mode) {
    if (mode < 0L || mode > 0xFFFFL) {
      throw new IllegalStateException(
          "REFUSED: PosixOwnershipOps.fchmod mode " + mode
              + " outside the word16 lane");
    }
    return (int) mode;
  }

  /** The {@code -1} errno distinction shared by all four legs (see the Note). */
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
        "PosixOwnershipOps downcall failed: " + facade + ": " + cause, cause);
  }

  /**
   * {@code int chown(const char* path, uid_t uid, gid_t gid)}: changes the
   * owner/group of {@code path}, following symlinks, like C; a uid/gid of
   * {@code (uid_t)-1} does not change that id. Success preserves errno;
   * {@code -1} publishes the captured errno.
   */
  @SuppressWarnings("restricted")
  public static int chown(Addr path, long uid, long gid) {
    MallocOps.flushCStdioIfNeeded();
    MethodHandle h = ownershipOp(ID_CHOWN, "chown");
    int iuid = checkedId(uid, "chown", "uid");
    int igid = checkedId(gid, "chown", "gid");
    MemorySegment cPath = pathSlice(path, "chown");
    MemorySegment state = ERRNO_STATE.get();
    try {
      int rc = (int) h.invokeExact(state, cPath, iuid, igid);
      return checkedResult(rc, state);
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      DeviceErrno.set(DeviceErrno.EINTR);
      return -1;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw failed("chown", t);
    }
  }

  /**
   * {@code int lchown(const char* path, uid_t uid, gid_t gid)}: the
   * no-follow form of {@link #chown} (changes the link itself when
   * {@code path} is a symbolic link), like C.
   */
  @SuppressWarnings("restricted")
  public static int lchown(Addr path, long uid, long gid) {
    MallocOps.flushCStdioIfNeeded();
    MethodHandle h = ownershipOp(ID_LCHOWN, "lchown");
    int iuid = checkedId(uid, "lchown", "uid");
    int igid = checkedId(gid, "lchown", "gid");
    MemorySegment cPath = pathSlice(path, "lchown");
    MemorySegment state = ERRNO_STATE.get();
    try {
      int rc = (int) h.invokeExact(state, cPath, iuid, igid);
      return checkedResult(rc, state);
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      DeviceErrno.set(DeviceErrno.EINTR);
      return -1;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw failed("lchown", t);
    }
  }

  /**
   * {@code int fchown(int fd, uid_t uid, gid_t gid)}: the descriptor form
   * of {@link #chown}. The fd rides the long lane and must fit the int32
   * C lane; an invalid descriptor is the kernel's to judge (EBADF).
   */
  @SuppressWarnings("restricted")
  public static int fchown(long fd, long uid, long gid) {
    MallocOps.flushCStdioIfNeeded();
    MethodHandle h = ownershipOp(ID_FCHOWN, "fchown");
    int ifd = checkedFd(fd, "fchown");
    int iuid = checkedId(uid, "fchown", "uid");
    int igid = checkedId(gid, "fchown", "gid");
    MemorySegment state = ERRNO_STATE.get();
    try {
      int rc = (int) h.invokeExact(state, ifd, iuid, igid);
      return checkedResult(rc, state);
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      DeviceErrno.set(DeviceErrno.EINTR);
      return -1;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw failed("fchown", t);
    }
  }

  /**
   * {@code int fchmod(int fd, mode_t mode)}: sets the file mode bits of
   * the descriptor form ({@code setFdMode}). The mode must fit the
   * pinned word16 lane; an invalid descriptor is the kernel's to judge
   * (EBADF).
   */
  @SuppressWarnings("restricted")
  public static int fchmod(long fd, long mode) {
    MallocOps.flushCStdioIfNeeded();
    MethodHandle h = ownershipOp(ID_FCHMOD, "fchmod");
    int ifd = checkedFd(fd, "fchmod");
    int imode = checkedMode(mode);
    MemorySegment state = ERRNO_STATE.get();
    try {
      int rc = (int) h.invokeExact(state, ifd, imode);
      return checkedResult(rc, state);
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      DeviceErrno.set(DeviceErrno.EINTR);
      return -1;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw failed("fchmod", t);
    }
  }
}
