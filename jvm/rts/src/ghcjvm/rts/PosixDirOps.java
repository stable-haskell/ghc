// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.Arena;
import java.lang.foreign.FunctionDescriptor;
import java.lang.foreign.Linker;
import java.lang.foreign.MemorySegment;
import java.lang.foreign.SymbolLookup;
import java.lang.foreign.ValueLayout;
import java.lang.invoke.MethodHandle;
import java.util.ArrayList;
import java.util.HashSet;
import java.util.List;
import java.util.Set;
import java.util.concurrent.ConcurrentHashMap;

/**
 * Native directory-stream ownership and navigation legs (slot dirrt57):
 * real libc {@code opendir}/{@code fdopendir}/{@code closedir}/
 * {@code telldir}/{@code rewinddir}/{@code seekdir} through the pinned
 * JDK Foreign Function &amp; Memory API (INV-FFI-001), bound lazily per
 * symbol through {@link PosixLibcLookup#candidates()} with
 * {@code captureCallState("errno")} exactly like {@link PosixTimesOps}.
 * The {@code readdir} leg (slot direntry58) holds the retained
 * per-stream lock across the native {@code readdir_r} downcall and the
 * bounded copy of the borrowed native entry, then publishes an owned
 * copy through the caller's out-cell; the native {@code DIR*} and the
 * native borrowed {@code dirent*} never escape (see below).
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
 *   <li>{@code ccall unsafe} {@code __hscore_readdir}:
 *       {@code (addr,addr,void#) -> [int32]}; {@code c_readdir ::
 *       Ptr CDir -> Ptr (Ptr CDirent) -> IO CInt} (pinned
 *       {@code HsUnix.c}). This leg calls libc {@code readdir} under
 *       the stream lock (the lock makes plain {@code readdir} safe on
 *       every profile, where the C {@code readdir_r} branch exists
 *       only to avoid that race), returns {@code 0} with a non-null
 *       out-cell on an entry, {@code 0} with a null out-cell at
 *       end-of-stream (the {@code readdir_r} branch of
 *       {@code __hscore_readdir}; the pinned Haskell
 *       {@code readDirStreamWithPtr} accepts both this and the
 *       glibc {@code -1} branch), and {@code -1} with the captured
 *       errno published on a native error or interruption. EOF
 *       preserves the errno cell exactly, so after the caller's
 *       {@code resetErrno} a {@code 0}/null result reads as EOF,
 *       matching {@code HsUnix.c}.</li>
 *   <li>{@code ccall unsafe} {@code __hscore_d_name}:
 *       {@code (addr,void#) -> [addr]}; {@code d_name ::
 *       Ptr CDirent -> IO CString} returns {@code d->d_name}.</li>
 *   <li>{@code ccall unsafe} {@code __hscore_d_type}:
 *       {@code (addr,void#) -> [int8]}; {@code d_type ::
 *       Ptr CDirent -> IO CChar} returns {@code d->d_type} as a
 *       signed {@code CChar} (sign-extended Java {@code byte}).</li>
 *   <li>{@code ccall unsafe} {@code __hscore_free_dirent}:
 *       {@code (addr,void#) -> []}; {@code c_freeDirEnt ::
 *       Ptr CDirent -> IO ()}. {@code HsUnix.c} frees only on the
 *       {@code readdir_r} branch (a no-op otherwise, and
 *       {@code free(NULL)} on null); this leg owns the copy, so it
 *       closes the copy, treats the null address as that no-op, and
 *       refuses a double free loudly.</li>
 * </ul>
 *
 * <p>Dirent layout: {@code offsetof(struct dirent, d_name)} comes
 * from {@link PosixLibcLookup#dNameOffsetFor} (21 Darwin, 19 Linux;
 * unknown OS refuses, never guesses); {@code d_type} is the byte
 * immediately before it on both pinned profiles (20 Darwin, 18
 * Linux). The owned copy is sized for the platform maximum at {@code d_name} bytes
 * (255-byte {@code NAME_MAX} plus NUL) with the {@code d_type} byte
 * at its offset and the name bytes plus NUL at {@code d_name}; a
 * native entry with no NUL inside that bound refuses fail-closed
 * instead of scanning unbounded native storage. The native entry
 * is copied while the stream lock is held, before any subsequent
 * {@code readdir} can invalidate its borrowed storage, and neither
 * the native {@code DIR*} nor the native entry pointer is ever
 * returned or wrapped in a guest {@link Addr}.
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
        FunctionDescriptor.ofVoid(ValueLayout.ADDRESS, ValueLayout.JAVA_LONG)),
    READDIR(
        "readdir_r",
        FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.ADDRESS,
            ValueLayout.ADDRESS, ValueLayout.ADDRESS));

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
    PosixFdOps.requireNativeProfile();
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
   * lock every operation (and {@code readdir}) must hold
   * across its downcall, and the closed flag guarded by that lock.
   */
  private static final class DirStream {
    final Object lock = new Object();
    final NativeSegment envelope;
    final MemorySegment dirPtr;
    /** Owned dirent copies handed out by {@link #readdir}; guarded by {@link #lock}. */
    final Set<NativeSegment> liveDirents = new HashSet<>();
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

  // The pinned Darwin dirent has a 1024-byte d_name. Linux has 256.
  private static int maxNameBytes(int offset) {
    return offset == 21 ? 1023 : 255;
  }

  /** One live owned dirent copy and the stream that produced it. */
  private static final class DirEntRecord {
    final NativeSegment segment;
    final DirStream stream;

    DirEntRecord(NativeSegment segment, DirStream stream) {
      this.segment = segment;
      this.stream = stream;
    }
  }

  /** Copy identity -> live record. Entries exist only between readdir and freeDirent/closedir. */
  private static final ConcurrentHashMap<NativeSegment, DirEntRecord> DIRENTs =
      new ConcurrentHashMap<>();

  /** Live dirent count (balance probe for checks; package-visible). */
  static int liveDirentCountForTest() {
    return DIRENTs.size();
  }

  /** Host {@code offsetof(struct dirent, d_name)}; refuses on an unknown OS. */
  private static int dNameOffset(String what) {
    String os = System.getProperty("os.name", "");
    int offset = PosixLibcLookup.dNameOffsetFor(os);
    if (offset < 0) {
      throw new IllegalStateException(
          "REFUSED: PosixDirOps " + what + " has no d_name offset for os.name=" + os);
    }
    return offset;
  }

  /** Strict pre-downcall resolution of a guest dirent copy (token must be 0). */
  private static DirEntRecord resolveEntry(Addr entry, String what, int nameOff) {
    if (entry == null) {
      throw refuseHandle(what, "with null Addr entry");
    }
    if (entry.profile() != Addr.Profile.NATIVE) {
      throw refuseHandle(what, "entry is not a NATIVE Addr");
    }
    if (entry.token != 0L) {
      throw refuseHandle(what, "opaque dirent handle token must be 0, have " + entry.token);
    }
    if (!(entry.owner instanceof NativeSegment seg)) {
      throw refuseHandle(what, "owner is not a NativeSegment");
    }
    if (seg.isClosed()) {
      throw refuseHandle(what, "dirent owner closed");
    }
    long expected = (long) nameOff + maxNameBytes(nameOff) + 1L;
    if (seg.byteSize() != expected) {
      throw refuseHandle(what, "dirent size " + seg.byteSize() + " is not " + expected);
    }
    DirEntRecord record = DIRENTs.get(seg);
    if (record == null) {
      throw refuseHandle(what, "unknown or already-freed directory entry");
    }
    return record;
  }

  /** Locked re-check that a dirent copy is still live (caller holds the stream lock). */
  private static void checkEntryLocked(DirEntRecord record, String what) {
    if (record.stream.closed) {
      throw refuseHandle(what, "owning directory stream already closed");
    }
    if (record.segment.isClosed()) {
      throw refuseHandle(what, "dirent owner closed");
    }
    if (DIRENTs.get(record.segment) != record) {
      throw refuseHandle(what, "unknown or already-freed directory entry");
    }
  }

  /** Pre-downcall validation of the caller's out-cell: a full 8-byte writable span. */
  private static NativeSegment validateOut(Addr out, String what) {
    if (out == null) {
      throw refuseHandle(what, "with null Addr output cell");
    }
    if (out.profile() != Addr.Profile.NATIVE) {
      throw refuseHandle(what, "output cell is not a NATIVE Addr");
    }
    if (!(out.owner instanceof NativeSegment seg) || seg.isClosed()) {
      throw refuseHandle(what, "output cell owner closed or missing");
    }
    long offset = out.token;
    long size = seg.byteSize();
    if (offset < 0L || offset > size - 8L) {
      throw new IllegalStateException(
          "REFUSED: PosixDirOps " + what + " output cell span "
              + Long.toUnsignedString(offset)
              + "+8 over segment of " + size);
    }
    if (seg.segment().isReadOnly()) {
      throw refuseHandle(what, "output cell owner is read-only");
    }
    out.refuseIfLiftedIntersect("PosixDirOps " + what, offset, 8L);
    return seg;
  }

  private static void publishOut(NativeSegment outSeg, long cellOff, NativeSegment copy) {
    NativePointerStoreOps.writeAddrOffAt(outSeg.addr(cellOff), 0L,
        copy == null ? Addr.nullAddr() : copy.addr(0L));
  }

  /**
   * Copies one borrowed native entry into a fresh owned segment while
   * the caller holds the stream lock. The name scan is bounded to
   * {@code maxNameBytes(nameOff) + 1} bytes at {@code d_name}; a missing NUL
   * inside that bound refuses fail-closed.
   */
  private static NativeSegment copyEntry(MemorySegment nativeEntry, int nameOff, int typeOff) {
    byte[] name = new byte[maxNameBytes(nameOff) + 1];
    int len = -1;
    for (int i = 0; i <= maxNameBytes(nameOff); i++) {
      byte b = nativeEntry.get(ValueLayout.JAVA_BYTE, (long) nameOff + i);
      name[i] = b;
      if (b == 0) {
        len = i;
        break;
      }
    }
    if (len < 0) {
      throw new IllegalStateException(
          "REFUSED: PosixDirOps readdir native entry name has no NUL within "
              + (maxNameBytes(nameOff) + 1) + " bytes");
    }
    NativeSegment copy = new NativeSegment((long) nameOff + maxNameBytes(nameOff) + 1L);
    copy.setByte(typeOff, nativeEntry.get(ValueLayout.JAVA_BYTE, (long) typeOff));
    for (int i = 0; i < len; i++) {
      copy.setByte((long) nameOff + i, name[i]);
    }
    copy.setByte((long) nameOff + len, (byte) 0);
    return copy;
  }

  /** Invalidates every live dirent copy of a consumed stream (caller holds its lock). */
  private static void invalidateLiveDirentsLocked(DirStream stream) {
    if (stream.liveDirents.isEmpty()) {
      return;
    }
    List<NativeSegment> live = new ArrayList<>(stream.liveDirents);
    stream.liveDirents.clear();
    for (NativeSegment seg : live) {
      DIRENTs.remove(seg);
      closeEnvelopeQuietly(seg);
    }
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
        invalidateLiveDirentsLocked(stream);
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

  /**
   * {@code int __hscore_readdir(DIR* dirp, struct dirent** out)}
   * ({@code ccall unsafe}: {@code (addr,addr,void#) -> [int32]}).
   * Holds the stream lock across the native {@code readdir_r} downcall
   * and the bounded copy in {@link #copyEntry}, registers the owned
   * copy, and publishes it as a pointer cell in the caller's out-cell
   * (the cell {@code peek}/{@code readAddrOffAddr#} reads). Returns
   * {@code 0} with a non-null cell on an entry and {@code 0} with a
   * null cell at EOF (errno cell preserved exactly, so a caller that
   * reset errno reads EOF as {@code 0}/null per {@code HsUnix.c});
   * a native null with a non-zero capture publishes that errno and
   * returns {@code -1}, as does an interrupted downcall after
   * publishing {@code EINTR}. Null, non-NATIVE, closed, fabricated,
   * or tampered stream handles and short/read-only/lifted output
   * cells refuse loudly before any downcall, errno untouched. Copy
   * failures close the fresh copy and refuse without publishing.
   */
  @SuppressWarnings("restricted")
  public static int readdir(Addr dir, Addr out) {
    int nameOff = dNameOffset("readdir");
    int typeOff = nameOff - 1;
    DirStream stream = resolve(dir, "readdir");
    NativeSegment outSeg = validateOut(out, "readdir");
    long cellOff = out.token;
    synchronized (stream.lock) {
      checkUsableLocked(stream, "readdir");
      if (outSeg.isClosed()) {
        throw refuseHandle("readdir", "output cell owner closed");
      }
      MethodHandle h = opHandle(Op.READDIR);
      // Note [Bounded native directory records]
      // On the two pinned LP64 ABIs readdir_r writes into a caller-owned
      // dirent. Allocate its fixed size plus a complete name, as in
      // HsUnix.c. Only this bounded allocation can be read here. The
      // returned pointer is used solely for an identity or NULL check.
      NativeSegment copy;
      try (Arena arena = Arena.ofConfined()) {
        MemorySegment state = arena.allocate(CAPTURE_LAYOUT);
        boolean darwin = nameOff == 21;
        long bytes = (darwin ? 1048L : 280L) + maxNameBytes(nameOff) + 1L;
        MemorySegment entry = arena.allocate(bytes, 8L);
        MemorySegment result = arena.allocate(ValueLayout.ADDRESS);
        int rc = (int) h.invokeExact(state, stream.dirPtr, entry, result);
        long returned = result.get(ValueLayout.ADDRESS, 0L).address();
        if (rc != 0 || returned == 0L) {
          publishOut(outSeg, cellOff, null);
          // HsUnix uses the reentrant convention on Darwin. On glibc
          // it returns -1 on NULL, with the caller's reset errno at EOF.
          if (rc != 0) {
            DeviceErrno.set(rc);
          }
          return darwin ? rc : -1;
        }
        if (returned != entry.address()) {
          throw refuseHandle("readdir", "unexpected native record pointer");
        }
        copy = copyEntry(entry, nameOff, typeOff);
      } catch (InterruptedException e) {
        Thread.currentThread().interrupt();
        DeviceErrno.set(DeviceErrno.EINTR);
        publishOut(outSeg, cellOff, null);
        return -1;
      } catch (IllegalStateException e) {
        throw e;
      } catch (Throwable t) {
        throw failed("readdir", t);
      }
      try {
        DirEntRecord record = new DirEntRecord(copy, stream);
        DIRENTs.put(copy, record);
        stream.liveDirents.add(copy);
        publishOut(outSeg, cellOff, copy);
      } catch (RuntimeException | Error e) {
        DIRENTs.remove(copy);
        stream.liveDirents.remove(copy);
        closeEnvelopeQuietly(copy);
        throw e;
      }
      return 0;
    }
  }

  /**
   * {@code char* __hscore_d_name(struct dirent* d)} ({@code ccall
   * unsafe}: {@code (addr,void#) -> [addr]}). Returns the owned
   * copy's {@code d_name} address (same owner, host offset); the
   * native borrowed name pointer never escapes. Unknown, freed,
   * drifted, wrong-size, or stream-closed entries refuse loudly.
   */
  public static Addr dName(Addr entry) {
    int nameOff = dNameOffset("dName");
    DirEntRecord record = resolveEntry(entry, "dName", nameOff);
    synchronized (record.stream.lock) {
      checkEntryLocked(record, "dName");
      return record.segment.addr((long) nameOff);
    }
  }

  /**
   * {@code char __hscore_d_type(struct dirent* d)} ({@code ccall
   * unsafe}: {@code (addr,void#) -> [int8]}). Returns the owned
   * copy's {@code d_type} byte widened from Java {@code byte}, i.e.
   * the signed {@code CChar} value sign-extended into the int lane.
   * Unknown, freed, drifted, wrong-size, or stream-closed entries
   * refuse loudly.
   */
  public static int dType(Addr entry) {
    int nameOff = dNameOffset("dType");
    DirEntRecord record = resolveEntry(entry, "dType", nameOff);
    synchronized (record.stream.lock) {
      checkEntryLocked(record, "dType");
      return record.segment.getByte((long) nameOff - 1L);
    }
  }

  /**
   * {@code void __hscore_free_dirent(struct dirent* d)}
   * ({@code ccall unsafe}: {@code (addr,void#) -> []}). Closes the
   * owned copy exactly once under the owning stream's lock; the
   * null address is the {@code free(NULL)} no-op of {@code HsUnix.c}.
   * A double free or any unknown, drifted, or stream-closed entry
   * refuses loudly instead of closing twice.
   */
  public static void freeDirent(Addr entry) {
    if (entry == Addr.nullAddr()) {
      return;
    }
    int nameOff = dNameOffset("freeDirent");
    DirEntRecord record = resolveEntry(entry, "freeDirent", nameOff);
    synchronized (record.stream.lock) {
      checkEntryLocked(record, "freeDirent");
      DIRENTs.remove(record.segment, record);
      record.stream.liveDirents.remove(record.segment);
      closeEnvelopeQuietly(record.segment);
    }
  }
}
