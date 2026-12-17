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
 * Directory-relative {@code *at} stat/mode/time legs (slot atops59):
 * real libc {@code fstatat}/{@code fchmodat} through the pinned JDK
 * Foreign Function &amp; Memory API (INV-FFI-001), bound lazily per
 * symbol through {@link PosixLibcLookup#candidates()} with
 * {@code captureCallState("errno")} exactly like {@link PosixFdOps}
 * and {@link PosixDirOps}. {@code utimensat} is not re-implemented:
 * {@link PosixFdOps#utimensat} already carries the exact
 * {@code (int, const char*, const struct timespec[2], int)} shape,
 * path/times validation, flag admission, and errno discipline this
 * lane needs, so {@link #utimensat} delegates to it verbatim.
 *
 * <p>Pinned rows served (labels and result reps verified against
 * ff48.tsv / final54.tsv; declarations in directory-1.3.10.0
 * {@code System/Directory/Internal/Posix.hsc} and
 * {@code System/Directory/Internal/C_utimensat.hsc}, plus
 * unix-2.8.8.0 {@code System/Posix/Files/Common.hsc}):
 * <ul>
 *   <li>{@code capi safe}
 *       {@code ghczuwrapperZC1ZCdirectoryzm1zi3zi10zi0ZCSystemziDirectoryziInternalziPosixZCfstatat}:
 *       {@code (int32,addr,addr,int32,void#) -> [int32]}; {@code
 *       c_fstatat :: CInt -> CString -> Ptr CStat -> CInt -> IO CInt}.</li>
 *   <li>{@code capi safe}
 *       {@code ghczuwrapperZC0ZCdirectoryzm1zi3zi10zi0ZCSystemziDirectoryziInternalziPosixZCfchmodat}:
 *       {@code (int32,addr,word32,int32,void#) -> [int32]}; {@code
 *       c_fchmodat :: CInt -> CString -> CMode -> CInt -> IO CInt}.</li>
 *   <li>{@code capi safe} {@code ...C_utimensat...utimensat} (directory)
 *       and {@code capi unsafe}
 *       {@code ghczuwrapperZC4ZCunixzm2zi8zi8zi0ZCSystemziPosixziFilesziCommonZCutimensat}
 *       (unix): {@code (int32,addr,addr,int32,void#) -> [int32]}; {@code
 *       c_utimensat :: DirFd -> FilePath -> Ptr Timespec -> ATFlags ->
 *       IO CInt}. Served by delegation (see above); the safe/unsafe
 *       distinction lives in the emitter, not in this callee.</li>
 * </ul>
 *
 * <p>Note [At59 Fstatat Fchmodat Utimensat]
 *
 * <p>Native symbols and stat size: {@code fstatat} resolves to {@code
 * fstatat$INODE64} on Darwin x86_64 (SDK 15.4 {@code sys/stat.h}:
 * {@code __DARWIN_INODE64(fstatat)} under {@code
 * __DARWIN_ONLY_64_BIT_INO_T=0}), bare {@code fstatat} on Darwin
 * arm64 and Linux — the {@link PosixTermOps} {@code fstat} discipline
 * ({@link PosixTermOps#isDarwinX86_64}); a bare-name fallback is
 * tried in the same candidate only after the suffixed name.
 * {@code fchmodat} is bare on both profiles. The output span is
 * exactly {@link PosixTermOps#statStructSize()} bytes (144 Darwin
 * and Linux x86_64, 128 Linux aarch64), the same pinned span
 * {@code PosixFdOps.stat} writes; a shorter buffer refuses before
 * any call. Field offsets stay with {@link PosixStatFieldsOps} /
 * {@link PosixTermOps}: this lane only fills the struct, it never
 * interprets it.
 *
 * <p>Flag ABI: {@code dirfd} (AT_FDCWD=-100 included) and {@code
 * flags} ride the int32 lane; out-of-lane values refuse loudly
 * before any call. Admitted flag words are exactly 0 and this OS's
 * {@code AT_SYMLINK_NOFOLLOW} ({@link
 * PosixLibcLookup#atSymlinkNofollowFor}: 0x20 Darwin, 0x100 Linux);
 * {@code fstatat} additionally admits Linux {@code AT_EMPTY_PATH}
 * (0x1000, glibc {@code fcntl.h}; absent on Darwin) alone and
 * combined with nofollow. {@code fchmodat} admits no empty-path
 * bit on either profile (its only defined flag is nofollow). Any
 * other bit, or an unknown OS, publishes {@code EINVAL} and answers
 * -1 with no syscall — the {@code PosixFdOps.utimensat} discipline —
 * so an untransported guest flag word can never reach the kernel
 * under a wrong meaning.
 *
 * <p>Path and storage validation replicate the {@code PosixFdOps}
 * path-row discipline before any downcall: the path must be a live
 * NATIVE {@link Addr} whose owner holds a NUL inside the remaining
 * span (bounded scan; only the bytes through the NUL cross), and
 * neither the path span nor the stat span may intersect a
 * registered lifted cell; the stat span must additionally lie
 * wholly in-span and not be read-only. Refusals throw before any
 * syscall with errno untouched and target bytes preserved. {@code
 * fchmodat}'s mode rides the int32 lane like {@code chmod}'s (the
 * CMode/word32 bits pass through verbatim).
 *
 * <p>Errno: on the -1 failure shape the captured C errno is
 * published to {@link DeviceErrno}; success preserves the cell
 * exactly, like C. A downcall that itself fails (linkage,
 * interruption) refuses loudly, never fabricating an errno.
 *
 * <p>Leases and threading: both new legs are synchronous downcalls
 * with no retained per-call state — memoized handles are published
 * once, and the errno capture segment is thread-local — so a safe
 * worker offload may run them concurrently on distinct worker
 * threads. The offload owns the lease discipline: the caller must
 * keep every {@link Addr} owner (path, stat buffer) live for the
 * whole call, exactly as for the {@code PosixFdOps} path rows; this
 * class never retains an owner past the call.
 */
public final class PosixAtOps {
  private PosixAtOps() {}

  /** Linux {@code AT_EMPTY_PATH} (glibc {@code fcntl.h}); -1 where undefined. */
  static int atEmptyPathFor(String osName) {
    if (PosixLibcLookup.isLinuxOs(osName)) {
      return 0x1000;
    }
    return -1;
  }

  /** Downcall descriptors; mode_t rides JAVA_INT (the chmod lane). */
  private enum Op {
    FSTATAT(
        FunctionDescriptor.of(
            ValueLayout.JAVA_INT, ValueLayout.JAVA_INT, ValueLayout.ADDRESS,
            ValueLayout.ADDRESS, ValueLayout.JAVA_INT)),
    FCHMODAT(
        FunctionDescriptor.of(
            ValueLayout.JAVA_INT, ValueLayout.JAVA_INT, ValueLayout.ADDRESS,
            ValueLayout.JAVA_INT, ValueLayout.JAVA_INT));

    final FunctionDescriptor descriptor;
    volatile MethodHandle handle;

    Op(FunctionDescriptor descriptor) {
      this.descriptor = descriptor;
    }

    String[] symbols() {
      if (this == FSTATAT && PosixTermOps.isDarwinX86_64()) {
        return new String[] {"fstatat$INODE64", "fstatat"};
      }
      return new String[] {this == FSTATAT ? "fstatat" : "fchmodat"};
    }

    String facade() {
      return this == FSTATAT ? "fstatat" : "fchmodat";
    }
  }

  /** Captured-state layout ({@code struct{int errno}}); leads each call. */
  @SuppressWarnings("restricted")
  private static final java.lang.foreign.StructLayout CAPTURE_LAYOUT =
      Linker.Option.captureStateLayout();

  /**
   * Carrier-thread-local preallocated errno capture segment (the
   * {@code PosixFdOps} W21-4 discipline): allocated once per thread,
   * overwritten by each downcall and read in the same straight-line
   * region, so safe-worker threads never share capture state.
   */
  private static final ThreadLocal<MemorySegment> ERRNO_STATE =
      ThreadLocal.withInitial(() -> Arena.ofAuto().allocate(CAPTURE_LAYOUT));

  /** Lazily links (and memoizes) one downcall handle; thread-safe per op. */
  @SuppressWarnings("restricted")
  private static MethodHandle opHandle(Op op) {
    MethodHandle h = op.handle;
    if (h == null) {
      synchronized (PosixAtOps.class) {
        h = op.handle;
        if (h == null) {
          h = bind(op);
          op.handle = h;
        }
      }
    }
    if (h == null) {
      throw refuseNoBinding(op.facade());
    }
    return h;
  }

  /** First allowlisted candidate providing a spelled symbol wins; null when unbound. */
  @SuppressWarnings("restricted")
  private static MethodHandle bind(Op op) {
    PosixFdOps.requireNativeAccess();
    for (String candidate : PosixLibcLookup.candidates()) {
      SymbolLookup lookup;
      try {
        lookup = SymbolLookup.libraryLookup(candidate, Arena.global());
      } catch (RuntimeException e) {
        continue;
      }
      for (String symbol : op.symbols()) {
        var found = lookup.find(symbol);
        if (found.isPresent()) {
          try {
            return Linker.nativeLinker()
                .downcallHandle(
                    found.get(), op.descriptor, Linker.Option.captureCallState("errno"));
          } catch (RuntimeException e) {
            return null;
          }
        }
      }
    }
    return null;
  }

  private static IllegalStateException refuseNoBinding(String facade) {
    return new IllegalStateException(
        "REFUSED: PosixAtOps " + facade + " has no libc binding on this JVM");
  }

  private static IllegalStateException failed(String facade, Throwable cause) {
    return new IllegalStateException(
        "REFUSED: PosixAtOps." + facade + " downcall failed: " + cause, cause);
  }

  private static int capturedErrno(MemorySegment state) {
    int captured = state.get(ValueLayout.JAVA_INT, 0L);
    // Empty capture on a -1 result: EINVAL placeholder, exactly like the
    // sibling PosixPathOps/CwdOps/FileChangeOps legs (never publish 0 or a
    // stale capture value as the failure errno).
    return captured != 0 ? captured : DeviceErrno.EINVAL;
  }

  /** The int32 lane check shared by dirfd/mode/flags (the {@code checkedFd} discipline). */
  private static int checkedInt32(long value, String what, String lane) {
    if (value != (int) value) {
      throw new IllegalStateException(
          "REFUSED: PosixAtOps " + what + " " + lane + " " + value
              + " outside the int32 lane");
    }
    return (int) value;
  }

  /** Live NATIVE owner segment for a storage/path Addr; refuses stop before any call. */
  private static NativeSegment liveSeg(Addr buf, String what) {
    if (buf == null) {
      throw new IllegalStateException("REFUSED: PosixAtOps " + what + " with null Addr");
    }
    if (buf.profile() != Addr.Profile.NATIVE) {
      throw new IllegalStateException(
          "REFUSED: PosixAtOps " + what + " address is not a NATIVE Addr");
    }
    if (!(buf.owner instanceof NativeSegment seg) || seg.isClosed()) {
      throw new IllegalStateException(
          "REFUSED: PosixAtOps " + what + " native Addr owner closed or missing");
    }
    return seg;
  }

  /**
   * The NUL-terminated path slice (the {@code PosixFdOps.pathSlice}
   * discipline): offset in-span, bounded NUL scan over the owner's
   * remaining span, lifted-intersection probe over exactly the bytes
   * through the NUL. A missing NUL refuses before any call.
   */
  private static MemorySegment pathSlice(Addr path, String what) {
    NativeSegment seg = liveSeg(path, what);
    long offset = path.token;
    long size = seg.byteSize();
    if (offset < 0L || Long.compareUnsigned(offset, size) > 0) {
      throw new IllegalStateException(
          "REFUSED: PosixAtOps " + what + " span " + Long.toUnsignedString(offset)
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
          "REFUSED: PosixAtOps " + what + " path has no NUL in " + remaining + " bytes");
    }
    path.refuseIfLiftedIntersect("PosixAtOps " + what, offset, len + 1L);
    return mem.asSlice(offset, len + 1L);
  }

  /**
   * The output storage slice (the {@code PosixFdOps.storageSlice}
   * output discipline): the full span in-span, target not read-only,
   * lifted-intersection probe over the whole span.
   */
  private static MemorySegment storageSliceOut(Addr buf, long count, String what) {
    NativeSegment seg = liveSeg(buf, what);
    long offset = buf.token;
    long size = seg.byteSize();
    if (offset < 0L
        || Long.compareUnsigned(offset, size) > 0
        || Long.compareUnsigned(count, size - offset) > 0) {
      throw new IllegalStateException(
          "REFUSED: PosixAtOps " + what + " span " + Long.toUnsignedString(offset)
              + "+" + Long.toUnsignedString(count) + " over segment of " + size);
    }
    if (seg.segment().isReadOnly()) {
      throw new IllegalStateException(
          "REFUSED: PosixAtOps " + what + " on read-only native storage");
    }
    buf.refuseIfLiftedIntersect("PosixAtOps " + what, offset, count);
    return seg.segment().asSlice(offset, count);
  }

  /**
   * Flag admission (see Note [At59 Fstatat Fchmodat Utimensat]):
   * true when the word is the host AT_SYMLINK_NOFOLLOW, optionally
   * combined with the host AT_EMPTY_PATH where that flag exists and
   * the caller admits it (fstatat only). Unknown OS admits nothing
   * but 0.
   */
  private static boolean flagAdmitted(long flag, boolean emptyPathOk) {
    String os = System.getProperty("os.name", "");
    int nofollow = PosixLibcLookup.atSymlinkNofollowFor(os);
    if (flag == 0L) {
      return true;
    }
    if (nofollow < 0) {
      return false;
    }
    if (flag == (long) nofollow) {
      return true;
    }
    if (emptyPathOk) {
      int empty = atEmptyPathFor(os);
      if (empty >= 0 && (flag == (long) empty || flag == (long) (nofollow | empty))) {
        return true;
      }
    }
    return false;
  }

  /**
   * {@code int fstatat(int dirfd, const char* path, struct stat* buf,
   * int flags)}: stat at the directory-relative path into the full
   * platform struct stat span (see Note [At59 Fstatat Fchmodat
   * Utimensat]). AT_FDCWD=-100 rides the int32 lane verbatim.
   *
   * @return 0 on success (errno preserved), or -1 with errno set
   *     (captured C errno, or EINVAL for an unadmitted flag word)
   */
  public static int fstatat(long fd, Addr path, Addr stat, long flags) {
    MallocOps.flushCStdioIfNeeded();
    MethodHandle h = opHandle(Op.FSTATAT);
    int idirfd = checkedInt32(fd, "fstatat", "dirfd");
    int iflags = checkedInt32(flags, "fstatat", "flags");
    if (!flagAdmitted(flags, true)) {
      DeviceErrno.set(DeviceErrno.EINVAL);
      return -1;
    }
    MemorySegment cPath = pathSlice(path, "fstatat");
    MemorySegment dst = storageSliceOut(stat, PosixTermOps.statStructSize(), "fstatat");
    MemorySegment state = ERRNO_STATE.get();
    try {
      int rc = (int) h.invokeExact(state, idirfd, cPath, dst, iflags);
      if (rc < 0) {
        DeviceErrno.set(capturedErrno(state));
      }
      return rc;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw failed("fstatat", t);
    }
  }

  /**
   * {@code int fchmodat(int dirfd, const char* path, mode_t mode, int
   * flags)}: change mode at the directory-relative path. Only 0 and
   * the host AT_SYMLINK_NOFOLLOW are admitted (see Note [At59
   * Fstatat Fchmodat Utimensat]).
   *
   * @return 0 on success (errno preserved), or -1 with errno set
   *     (captured C errno, or EINVAL for an unadmitted flag word)
   */
  public static int fchmodat(long fd, Addr path, long mode, long flags) {
    MallocOps.flushCStdioIfNeeded();
    MethodHandle h = opHandle(Op.FCHMODAT);
    int idirfd = checkedInt32(fd, "fchmodat", "dirfd");
    int imode = checkedInt32(mode, "fchmodat", "mode");
    int iflags = checkedInt32(flags, "fchmodat", "flags");
    if (!flagAdmitted(flags, false)) {
      DeviceErrno.set(DeviceErrno.EINVAL);
      return -1;
    }
    MemorySegment cPath = pathSlice(path, "fchmodat");
    MemorySegment state = ERRNO_STATE.get();
    try {
      int rc = (int) h.invokeExact(state, idirfd, cPath, imode, iflags);
      if (rc < 0) {
        DeviceErrno.set(capturedErrno(state));
      }
      return rc;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw failed("fchmodat", t);
    }
  }

  /**
   * {@code int utimensat(int dirfd, const char* path, const struct
   * timespec times[2], int flag)}: delegated verbatim to {@link
   * PosixFdOps#utimensat}, whose behavior (validation, flag
   * admission, NULL-times crossing, errno) already matches this
   * lane's contract exactly. See Note [At59 Fstatat Fchmodat
   * Utimensat] and Note [W296 Timestamp Setters And Dlopen] there.
   */
  public static int utimensat(long fd, Addr path, Addr times, long flags) {
    return PosixFdOps.utimensat(fd, path, times, flags);
  }
}
