// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.Arena;
import java.lang.foreign.FunctionDescriptor;
import java.lang.foreign.Linker;
import java.lang.foreign.MemorySegment;
import java.lang.foreign.SymbolLookup;
import java.lang.foreign.ValueLayout;
import java.lang.invoke.MethodHandle;
import java.util.concurrent.ConcurrentHashMap;

/**
 * Native directory-stream ownership and navigation legs (slot dirrt57):
 * real libc {@code opendir}/{@code fdopendir}/{@code closedir}/
 * {@code telldir}/{@code rewinddir}/{@code seekdir} through the pinned
 * JDK Foreign Function &amp; Memory API (INV-FFI-001), bound lazily per
 * symbol through {@link PosixLibcLookup#candidates()} with
 * {@code captureCallState("errno")} exactly like {@link PosixTimesOps}.
 * No {@code readdir} leg yet: this slice owns the stream handle and its
 * cursor navigation only, and retains the per-stream lock the future
 * {@code readdir} integration must synchronize on.
 *
 * <p>Pinned unix-2.8.8.0 rows served (labels and result reps verified
 * against ff48.tsv / final54.tsv; Haskell declarations in
 * {@code System/Posix/Directory.hsc} and
 * {@code System/Posix/Directory/Common.hsc}):
 * <ul>
 *   <li>{@code capi unsafe} {@code ...ZC...ZCopendir} (three wrappers:
 *       plain {@code CString}, {@code ByteString}, {@code PosixPath}):
 *       {@code (addr,void#) -> [addr]}; {@code c_opendir :: CString ->
 *       IO (Ptr CDir)} with {@code throwErrnoPathIfNullRetry}.</li>
 *   <li>{@code capi unsafe}
 *       {@code ghczuwrapperZC0ZCunixzm2zi8zi8zi0ZCSystemziPosixziDirectoryziCommonZCfdopendir}:
 *       {@code (int32,void#) -> [addr]}; {@code c_fdopendir :: CInt ->
 *       IO (Ptr CDir)}. The capi spelling is load-bearing (macOS system
 *       headers alias the bare symbol; see the pinned declaration).</li>
 *   <li>{@code ccall unsafe} {@code closedir}: {@code (addr,void#) ->
 *       [int32]}; {@code c_closedir :: Ptr CDir -> IO CInt} behind
 *       {@code throwErrnoIfMinus1Retry_ "closeDirStream"}.</li>
 *   <li>{@code ccall unsafe} {@code telldir}: {@code (addr,void#) ->
 *       [int64]}; {@code c_telldir :: Ptr CDir -> IO CLong}. The pinned
 *       wrapper wraps the raw value unchecked, so this leg returns the
 *       libc bits verbatim and only publishes errno on the -1 error
 *       shape.</li>
 *   <li>{@code ccall unsafe} {@code rewinddir}: {@code (addr,void#) ->
 *       []}; {@code c_rewinddir :: Ptr CDir -> IO ()}.</li>
 *   <li>{@code ccall unsafe} {@code seekdir}: {@code (addr,int64,void#)
 *       -> []}; {@code c_seekdir :: Ptr CDir -> CLong -> IO ()}. CLong
 *       is int64 on both pinned LP64 profiles.</li>
 * </ul>
 *
 * <p>Ownership model (opaque Addr-backed handles):
 * <ul>
 *   <li>Every successful open allocates exactly one 8-byte
 *       {@link NativeSegment} envelope holding the native {@code DIR*}
 *       address bits at offset 0; the returned {@link Addr} is that
 *       envelope at token 0. The native {@code DIR*} segment itself is
 *       retained only inside the private registry record: no public
 *       method returns it, derives an {@link Addr} from it, or lets a
 *       stale pointer escape, so a closed stream can never be navigated
 *       through a surviving raw pointer.</li>
 *   <li>A {@link ConcurrentHashMap} registry maps envelope identity to
 *       the stream record ({@code envelope}, native {@code DIR*},
 *       retained lock, closed flag). Resolution is strict and happens
 *       before any downcall: null Addr, non-NATIVE profile, non-zero
 *       token, non-{@code NativeSegment} owner, closed envelope, wrong
 *       envelope size, unknown/fabricated envelope, or envelope bits
 *       that no longer match the retained {@code DIR*} all refuse
 *       loudly with errno untouched. The token must stay exactly 0:
 *       {@code plusAddr#} drift on an opaque stream handle is a guest
 *       defect, not a sub-handle.</li>
 *   <li>Every operation synchronizes on the stream's retained lock
 *       (held across the downcall), and {@code closedir} marks the
 *       stream closed and deregisters it under that same lock before
 *       the native call, then closes the envelope exactly once. A
 *       second {@code closedir}, or any navigation after close, refuses
 *       loudly instead of re-entering freed native storage. Cleanup
 *       balances: open paths register exactly one stream or close the
 *       native stream again on setup failure; {@code closedir} consumes
 *       the stream exactly once even when the downcall reports an
 *       error or is interrupted.</li>
 * </ul>
 *
 * <p>Errno: every downcall carries {@code captureCallState("errno")};
 * the captured value is published to {@link DeviceErrno} only on the
 * failure shape each C entry point reports (null return for
 * {@code opendir}/{@code fdopendir}, non-zero for {@code closedir}, -1
 * with a non-zero capture for {@code telldir}). Success preserves the
 * cell exactly, like C. {@code rewinddir}/{@code seekdir} return void
 * in C, so no failure shape exists to publish; the pinned Haskell
 * wrappers likewise ignore their errors. An interrupted downcall
 * restores the interrupt flag, publishes {@code EINTR}, and returns
 * the entry point's failure sentinel (null / -1). Argument refusals
 * throw before any downcall and never touch errno or native state.
 *
 * <p>{@code fdopendir} ownership follows POSIX and the pinned Haskell
 * wrapper: on success the stream owns the fd ({@code closedir} closes
 * it); on failure this leg does not close the fd, because
 * {@code unsafeOpenDirStreamFd} closes it explicitly.
 */
public final class PosixDirOps {
  private PosixDirOps() {}

  /** Envelope size in bytes: exactly one native pointer word. */
  private static final long ENVELOPE_BYTES = 8L;

  /** Downcall descriptors in dispatch order; CLong rides JAVA_LONG (LP64). */
  private enum Op {
    OPENDIR(
        "opendir",
        FunctionDescriptor.of(ValueLayout.ADDRESS, ValueLayout.ADDRESS)),
    FDOPENDIR(
        "fdopendir",
        FunctionDescriptor.of(ValueLayout.ADDRESS, ValueLayout.JAVA_INT)),
    CLOSEDIR(
        "closedir",
        FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.ADDRESS)),
    TELLDIR(
        "telldir",
        FunctionDescriptor.of(ValueLayout.JAVA_LONG, ValueLayout.ADDRESS)),
    REWINDDIR(
        "rewinddir",
        FunctionDescriptor.ofVoid(ValueLayout.ADDRESS)),
    SEEKDIR(
        "seekdir",
        FunctionDescriptor.ofVoid(ValueLayout.ADDRESS, ValueLayout.JAVA_LONG));

    final String symbol;
    final FunctionDescriptor descriptor;
    volatile MethodHandle handle;

    Op(String symbol, FunctionDescriptor descriptor) {
      this.symbol = symbol;
      this.descriptor = descriptor;
    }
  }

  /** Captured-state layout ({@code struct{int errno}}); leads each call. */
  @SuppressWarnings("restricted")
  private static final java.lang.foreign.StructLayout CAPTURE_LAYOUT =
      Linker.Option.captureStateLayout();

  /**
   * Lazily links (and memoizes) one downcall handle; thread-safe per op.
   * The first allowlisted candidate providing the symbol wins, exactly
   * like the {@code PosixTimesOps} bind helper.
   */
  @SuppressWarnings("restricted")
  private static MethodHandle opHandle(Op op) {
    MethodHandle h = op.handle;
    if (h == null) {
      synchronized (PosixDirOps.class) {
        h = op.handle;
        if (h == null) {
          h = bind(op);
          op.handle = h;
        }
      }
    }
    if (h == null) {
      throw refuseNoBinding(op.symbol);
    }
    return h;
  }

  /** First allowlisted candidate providing {@code op.symbol} wins; null when unbound. */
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
      var found = lookup.find(op.symbol);
      if (found.isPresent()) {
        try {
          return Linker.nativeLinker()
              .downcallHandle(
                  found.get(),
                  op.descriptor,
                  Linker.Option.captureCallState("errno"));
        } catch (RuntimeException e) {
          return null;
        }
      }
    }
    return null;
  }

  private static IllegalStateException refuseNoBinding(String symbol) {
    return new IllegalStateException(
        "REFUSED: PosixDirOps " + symbol + " has no libc binding on this JVM");
  }

  private static int capturedErrno(MemorySegment state) {
    return state.get(ValueLayout.JAVA_INT, 0L);
  }

  private static IllegalStateException failed(String symbol, Throwable cause) {
    return new IllegalStateException(
        "REFUSED: PosixDirOps." + symbol + " downcall failed: " + cause, cause);
  }

  /**
   * One live directory stream: the guest-visible Addr-backed envelope,
   * the retained native {@code DIR*} (never exposed), the per-stream
   * lock every operation (and the future {@code readdir}) must hold
   * across its downcall, and the closed flag guarded by that lock.
   */
  private static final class DirStream {
    final Object lock = new Object();
    final NativeSegment envelope;
    final MemorySegment dirPtr;
    boolean closed;

    DirStream(NativeSegment envelope, MemorySegment dirPtr) {
      this.envelope = envelope;
      this.dirPtr = dirPtr;
    }
  }

  /** Envelope identity -&gt; live stream. Entries exist only between open and closedir. */
  private static final ConcurrentHashMap<NativeSegment, DirStream> STREAMS =
      new ConcurrentHashMap<>();

  /** Live stream count (balance probe for checks; package-visible). */
  static int liveStreamCountForTest() {
    return STREAMS.size();
  }

  /**
   * Registers one freshly opened native stream behind a fresh envelope
   * and returns the guest handle ({@code envelope.addr(0)}). If setup
   * fails after the native open succeeded, the native stream is closed
   * again best-effort so no {@code DIR*} leaks, and the failure refuses
   * loudly.
   */
  private static Addr register(MemorySegment dirPtr) {
    NativeSegment envelope = null;
    try {
      envelope = new NativeSegment(ENVELOPE_BYTES);
      envelope.setLong(0L, dirPtr.address());
      DirStream stream = new DirStream(envelope, dirPtr);
      if (STREAMS.putIfAbsent(envelope, stream) != null) {
        throw new IllegalStateException("envelope identity already registered");
      }
      return envelope.addr(0L);
    } catch (RuntimeException | Error e) {
      if (envelope != null) {
        STREAMS.remove(envelope);
      }
      closeNativeQuietly(dirPtr);
      if (envelope != null) {
        closeEnvelopeQuietly(envelope);
      }
      throw new IllegalStateException(
          "REFUSED: PosixDirOps could not register the opened directory stream: " + e, e);
    }
  }

  /** Best-effort native {@code closedir} for a stream that never reached a guest. */
  private static void closeNativeQuietly(MemorySegment dirPtr) {
    try {
      MethodHandle h = opHandle(Op.CLOSEDIR);
      try (Arena arena = Arena.ofConfined()) {
        @SuppressWarnings("restricted")
        MemorySegment state = arena.allocate(CAPTURE_LAYOUT);
        h.invokeExact(state, dirPtr);
      }
    } catch (Throwable ignored) {
      // Balance is best-effort on the setup-failure path; the loud
      // refusal in register(...) is the observable outcome.
    }
  }

  private static void closeEnvelopeQuietly(NativeSegment envelope) {
    try {
      envelope.close();
    } catch (RuntimeException ignored) {
      // Already closed or scope state raced; the registry is authoritative.
    }
  }

  /**
   * Strict pre-downcall resolution of a guest stream handle. Refuses
   * (errno untouched, no native call) on: null Addr, non-NATIVE
   * profile, non-zero token, missing/non-segment owner, closed owner,
   * wrong envelope size, and any envelope absent from the registry
   * (fabricated or already consumed by {@code closedir}). The caller
   * must then hold the stream lock and re-check {@code closed} plus
   * the envelope bits via {@link #checkUsableLocked} before invoking.
   */
  private static DirStream resolve(Addr dir, String what) {
    if (dir == null) {
      throw refuseHandle(what, "null Addr");
    }
    if (dir.profile() != Addr.Profile.NATIVE) {
      throw refuseHandle(what, "address is not a NATIVE Addr");
    }
    if (dir.token != 0L) {
      throw refuseHandle(what, "opaque stream handle token must be 0, have " + dir.token);
    }
    if (!(dir.owner instanceof NativeSegment seg)) {
      throw refuseHandle(what, "owner is not a NativeSegment");
    }
    if (seg.isClosed()) {
      throw refuseHandle(what, "envelope owner closed");
    }
    if (seg.byteSize() != ENVELOPE_BYTES) {
      throw refuseHandle(what, "envelope size " + seg.byteSize() + " is not 8");
    }
    DirStream stream = STREAMS.get(seg);
    if (stream == null) {
      throw refuseHandle(what, "unknown or already-closed directory stream");
    }
    return stream;
  }

  /**
   * Locked usability re-check: the stream must still be open and the
   * envelope bits must still name exactly the retained native
   * {@code DIR*} (a guest write into the envelope refuses before any
   * downcall rather than redirecting a native call at forged bits).
   */
  private static void checkUsableLocked(DirStream stream, String what) {
    if (stream.closed) {
      throw refuseHandle(what, "directory stream already closed");
    }
    if (stream.envelope.isClosed()) {
      throw refuseHandle(what, "envelope owner closed");
    }
    long bits = stream.envelope.getLong(0L);
    if (bits != stream.dirPtr.address()) {
      throw refuseHandle(what, "envelope bits no longer match the retained stream");
    }
  }

  private static IllegalStateException refuseHandle(String what, String detail) {
    return new IllegalStateException("REFUSED: PosixDirOps " + what + " " + detail);
  }

  /**
   * The NUL-terminated path slice for {@link #opendir}: direction-aware
   * validation BEFORE any syscall, mirroring {@code PosixFdOps.pathSlice}
   * (null, non-NATIVE, closed/missing owner, and overruns refuse; a
   * missing NUL inside the owner's remaining span refuses; any
   * FULL-range intersection with a registered lifted cell refuses).
   * On refusal there is no native call and errno is untouched.
   */
  private static MemorySegment pathSlice(Addr path) {
    if (path == null) {
      throw refuseHandle("opendir", "with null Addr path");
    }
    if (path.profile() != Addr.Profile.NATIVE) {
      throw refuseHandle("opendir", "path address is not a NATIVE Addr");
    }
    if (!(path.owner instanceof NativeSegment seg) || seg.isClosed()) {
      throw refuseHandle("opendir", "path native Addr owner closed or missing");
    }
    long offset = path.token;
    long size = seg.byteSize();
    if (offset < 0L || Long.compareUnsigned(offset, size) > 0) {
      throw new IllegalStateException(
          "REFUSED: PosixDirOps opendir path span "
              + Long.toUnsignedString(offset)
              + " over segment of "
              + size);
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
          "REFUSED: PosixDirOps opendir path has no NUL in " + remaining + " bytes");
    }
    if (seg.hasLiftedCells()) {
      path.refuseIfLiftedIntersect("PosixDirOps opendir", offset, len + 1);
    }
    return mem.asSlice(offset, len + 1);
  }

  /**
   * {@code DIR* opendir(const char* path)} ({@code capi unsafe} wrapper
   * labels {@code ...ZCopendir} x3: {@code (addr,void#) -> [addr]}).
   * The path rides {@link #pathSlice}; on success the returned handle
   * is the opaque Addr-backed envelope (see the class ownership
   * model). On a native null return, publishes the captured errno
   * (EINVAL when the capture is empty) and returns
   * {@link Addr#nullAddr()}; success preserves the errno cell. An
   * interrupted downcall publishes {@code EINTR} and returns null.
   */
  @SuppressWarnings("restricted")
  public static Addr opendir(Addr path) {
    MemorySegment slice = pathSlice(path);
    MethodHandle h = opHandle(Op.OPENDIR);
    MemorySegment dirPtr;
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment state = arena.allocate(CAPTURE_LAYOUT);
      dirPtr = (MemorySegment) h.invokeExact(state, slice);
      if (dirPtr.address() == 0L) {
        int captured = capturedErrno(state);
        DeviceErrno.set(captured != 0 ? captured : DeviceErrno.EINVAL);
        return Addr.nullAddr();
      }
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      DeviceErrno.set(DeviceErrno.EINTR);
      return Addr.nullAddr();
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw failed("opendir", t);
    }
    return register(dirPtr);
  }

  /**
   * {@code DIR* fdopendir(int fd)} ({@code capi unsafe} wrapper label
   * {@code ...ZCfdopendir}: {@code (int32,void#) -> [addr]}; the
   * {@code long} parameter carries the int32 JSTG lane and refuses
   * outside it). On success the stream owns the fd and
   * {@link #closedir} closes it; on a native null return the captured
   * errno is published (EINVAL when empty), {@link Addr#nullAddr()}
   * is returned, and the fd is left open for the caller (the pinned
   * Haskell wrapper closes it). Success preserves the errno cell.
   */
  @SuppressWarnings("restricted")
  public static Addr fdopendir(long fd) {
    if (fd != (int) fd) {
      throw new IllegalStateException(
          "REFUSED: PosixDirOps fdopendir fd " + fd + " outside the int32 lane");
    }
    int ifd = (int) fd;
    MethodHandle h = opHandle(Op.FDOPENDIR);
    MemorySegment dirPtr;
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment state = arena.allocate(CAPTURE_LAYOUT);
      dirPtr = (MemorySegment) h.invokeExact(state, ifd);
      if (dirPtr.address() == 0L) {
        int captured = capturedErrno(state);
        DeviceErrno.set(captured != 0 ? captured : DeviceErrno.EINVAL);
        return Addr.nullAddr();
      }
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      DeviceErrno.set(DeviceErrno.EINTR);
      return Addr.nullAddr();
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw failed("fdopendir", t);
    }
    return register(dirPtr);
  }

  /**
   * {@code int closedir(DIR* dirp)} ({@code ccall unsafe}:
   * {@code (addr,void#) -> [int32]}). Consumes the stream exactly
   * once: under the retained stream lock the stream is marked closed
   * and deregistered before the downcall, the native stream (and, for
   * {@code fdopendir}, its fd) is closed by libc, and the envelope is
   * closed exactly once afterwards regardless of outcome. Returns the
   * libc result verbatim; a non-zero result publishes the captured
   * errno (EBADF when empty), success preserves the cell, and an
   * interrupted downcall publishes {@code EINTR} and returns -1.
   * Unknown, fabricated, or already-closed handles (including a
   * second {@code closedir}) refuse loudly before any downcall.
   */
  @SuppressWarnings("restricted")
  public static int closedir(Addr dir) {
    DirStream stream = resolve(dir, "closedir");
    synchronized (stream.lock) {
      checkUsableLocked(stream, "closedir");
      MethodHandle h = opHandle(Op.CLOSEDIR);
      stream.closed = true;
      STREAMS.remove(stream.envelope, stream);
      try {
        try (Arena arena = Arena.ofConfined()) {
          MemorySegment state = arena.allocate(CAPTURE_LAYOUT);
          int rc = (int) h.invokeExact(state, stream.dirPtr);
          if (rc != 0) {
            int captured = capturedErrno(state);
            DeviceErrno.set(captured != 0 ? captured : DeviceErrno.EBADF);
          }
          return rc;
        }
      } catch (InterruptedException e) {
        Thread.currentThread().interrupt();
        DeviceErrno.set(DeviceErrno.EINTR);
        return -1;
      } catch (IllegalStateException e) {
        throw e;
      } catch (Throwable t) {
        throw failed("closedir", t);
      } finally {
        closeEnvelopeQuietly(stream.envelope);
      }
    }
  }

  /**
   * {@code long telldir(DIR* dirp)} ({@code ccall unsafe}:
   * {@code (addr,void#) -> [int64]}; CLong rides the {@code long}
   * lane). Returns the libc position bits verbatim (the pinned
   * Haskell wrapper wraps them unchecked); on the -1 error shape a
   * non-zero captured errno is published, and an interrupted downcall
   * publishes {@code EINTR} and returns -1. Success preserves the
   * errno cell. Stale or forged handles refuse loudly before any
   * downcall, under the retained stream lock.
   */
  @SuppressWarnings("restricted")
  public static long telldir(Addr dir) {
    DirStream stream = resolve(dir, "telldir");
    synchronized (stream.lock) {
      checkUsableLocked(stream, "telldir");
      MethodHandle h = opHandle(Op.TELLDIR);
      try (Arena arena = Arena.ofConfined()) {
        MemorySegment state = arena.allocate(CAPTURE_LAYOUT);
        long rc = (long) h.invokeExact(state, stream.dirPtr);
        if (rc == -1L) {
          int captured = capturedErrno(state);
          if (captured != 0) {
            DeviceErrno.set(captured);
          }
        }
        return rc;
      } catch (InterruptedException e) {
        Thread.currentThread().interrupt();
        DeviceErrno.set(DeviceErrno.EINTR);
        return -1L;
      } catch (IllegalStateException e) {
        throw e;
      } catch (Throwable t) {
        throw failed("telldir", t);
      }
    }
  }

  /**
   * {@code void rewinddir(DIR* dirp)} ({@code ccall unsafe}:
   * {@code (addr,void#) -> []}). C returns void, so there is no
   * failure shape to publish; an interrupted downcall publishes
   * {@code EINTR} and returns (the pinned Haskell wrapper ignores
   * errors here, exactly like native). Stale or forged handles
   * refuse loudly before any downcall, under the retained stream
   * lock.
   */
  @SuppressWarnings("restricted")
  public static void rewinddir(Addr dir) {
    DirStream stream = resolve(dir, "rewinddir");
    synchronized (stream.lock) {
      checkUsableLocked(stream, "rewinddir");
      MethodHandle h = opHandle(Op.REWINDDIR);
      try (Arena arena = Arena.ofConfined()) {
        MemorySegment state = arena.allocate(CAPTURE_LAYOUT);
        h.invokeExact(state, stream.dirPtr);
      } catch (InterruptedException e) {
        Thread.currentThread().interrupt();
        DeviceErrno.set(DeviceErrno.EINTR);
      } catch (IllegalStateException e) {
        throw e;
      } catch (Throwable t) {
        throw failed("rewinddir", t);
      }
    }
  }

  /**
   * {@code void seekdir(DIR* dirp, long loc)} ({@code ccall unsafe}:
   * {@code (addr,int64,void#) -> []}; {@code loc} is the CLong lane
   * and every {@code long} value is in-lane). C returns void, so
   * there is no failure shape to publish (an out-of-range position
   * is a native no-op the pinned Haskell wrapper ignores); an
   * interrupted downcall publishes {@code EINTR} and returns. Stale
   * or forged handles refuse loudly before any downcall, under the
   * retained stream lock.
   */
  @SuppressWarnings("restricted")
  public static void seekdir(Addr dir, long loc) {
    DirStream stream = resolve(dir, "seekdir");
    synchronized (stream.lock) {
      checkUsableLocked(stream, "seekdir");
      MethodHandle h = opHandle(Op.SEEKDIR);
      try (Arena arena = Arena.ofConfined()) {
        MemorySegment state = arena.allocate(CAPTURE_LAYOUT);
        h.invokeExact(state, stream.dirPtr, loc);
      } catch (InterruptedException e) {
        Thread.currentThread().interrupt();
        DeviceErrno.set(DeviceErrno.EINTR);
      } catch (IllegalStateException e) {
        throw e;
      } catch (Throwable t) {
        throw failed("seekdir", t);
      }
    }
  }
}
