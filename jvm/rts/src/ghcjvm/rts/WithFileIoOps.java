// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.IOException;
import java.nio.ByteBuffer;
import java.nio.channels.FileChannel;
import java.nio.charset.StandardCharsets;
import java.nio.file.AccessDeniedException;
import java.nio.file.FileAlreadyExistsException;
import java.nio.file.Files;
import java.nio.file.NoSuchFileException;
import java.nio.file.NotDirectoryException;
import java.nio.file.OpenOption;
import java.nio.file.Path;
import java.nio.file.StandardOpenOption;
import java.util.ArrayList;
import java.util.List;
import java.util.Objects;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.atomic.AtomicInteger;

/**
 * Safe {@code withFile} / {@code withBinaryFile} / {@code withFileBlocking}
 * handle lane (Goal 0005 w256-02).
 *
 * <p>Diagnosis: {@code job-1692} and {@code job-1669} hit {@code bad exit
 * code (3)} across {@code withFile001/002}, {@code withBinaryFile001/002}
 * and {@code withFileBlocking001/002} ({@code libraries/base/tests/IO}):
 * a raw uncaught Java exception on the open/close/flush path escapes the
 * primop lowering and the launcher maps it to {@link Abi#EXIT_LINK}.
 * Every entry here fails closed with a structured {@link IoError} (an
 * {@link IOException}, catchable by Haskell {@code catch} and rendered by
 * the top handler as an {@code IOError}), never a raw uncaught exception.
 *
 * <p>Semantics (GHC {@code GHC.Internal.IO.Handle.Text} / {@code
 * GHC.Internal.System.IO}: {@code withFile :: FilePath -> IOMode ->
 * (Handle -> IO r) -> IO r}):
 * <ul>
 *   <li>Bracket: the {@code use} action runs between open and close; close
 *   runs exactly once even when {@code use} throws, the primary failure is
 *   preserved, and a close failure on the exceptional path is attached as
 *   suppressed (never masking the primary). An open failure never runs
 *   {@code use}. Close is idempotent: double close is a silent no-op.</li>
 *   <li>Binary vs text: binary handles move bytes unchanged; text handles
 *   apply universal-newline translation (read: {@code CRLF}/{@code CR}
 *   become {@code LF}; write: {@code LF} becomes {@code CRLF}).</li>
 *   <li>Non-blocking flag: recorded per handle. {@code withFileBlocking}
 *   opens with the blocking flag set; the other entries open non-blocking.
 *   Regular-file channels perform blocking I/O regardless; the flag is the
 *   handle's declared mode, queryable and settable, and never leaks an
 *   OS error for a mode the platform cannot honor.</li>
 * </ul>
 *
 * <p>Threading and roots (INV-STACK-001..005, INV-HEAP-001/002): handles
 * are plain table ids; no {@link Closure} escapes (INV-HEAP-005). The
 * table is a process-global {@link ConcurrentHashMap}; every public entry
 * is thread-safe. Blocking I/O here runs on the calling thread; the
 * capability-releasing async legs ({@link SafeIoOps}) are untouched.
 */
public final class WithFileIoOps {
  private WithFileIoOps() {}

  /*
   * Note [WithFile handle identity]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * A Handle is a thin wrapper over a monotonically increasing int id in
   * HANDLES. The id is stable for the handle's lifetime; after close the
   * entry is removed and the id never reused while a live reference could
   * observe it (the counter never wraps within a process lifetime: it
   * faults closed at Integer.MAX_VALUE). Use-after-close and unknown ids
   * fail closed with IoError/EBADF, never a NullPointerException (See Note
   * [WithFile structured errors]).
   */

  /*
   * Note [WithFile structured errors]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The historic rc=3 came from raw Throwables (NullPointerException on a
   * missing entry, UncheckedIOException from NIO, SecurityException from
   * the sandbox) escaping into the launcher, which maps them to
   * Abi.EXIT_LINK. Every public entry below catches those and rethrows a
   * single structured type, IoError, carrying the GHC operation name
   * ("openFile", "hClose", "hFlush", ...), the path, and a POSIX errno so
   * Haskell catch sees one catchable IOException shape. Validation of
   * null/empty/unknown inputs likewise throws IoError/EINVAL rather than
   * NullPointerException/IllegalArgumentException (See Note [WithFile
   * handle identity]).
   */

  /** GHC {@code IOMode}: {@code ReadMode} / {@code WriteMode} / {@code AppendMode} / {@code ReadWriteMode}. */
  public enum Mode {
    READ,
    WRITE,
    APPEND,
    READ_WRITE
  }

  /** GHC {@code SeekMode}: {@code AbsoluteSeek} / {@code RelativeSeek} / {@code SeekFromEnd}. */
  public enum SeekMode {
    ABSOLUTE,
    RELATIVE,
    FROM_END
  }

  /** GHC {@code BufferMode} (files default to block buffering, as on native). */
  public enum BufferMode {
    NO_BUFFERING,
    LINE_BUFFERING,
    BLOCK_BUFFERING
  }

  /**
   * Structured handle failure: the only checked failure any entry in this
   * class throws. Carries the GHC operation name, the path, and a POSIX
   * errno (0 when the failure has no errno meaning, e.g. a closed-handle
   * logic refusal still reports EBADF like native GHC).
   */
  public static final class IoError extends IOException {
    private static final long serialVersionUID = 1L;
    private final String operation;
    private final String path;
    private final int errno;
    private final String detail;

    IoError(String operation, String path, int errno, String message, Throwable cause) {
      // C errno semantics (mirrors DeviceWrite/PosixFdOps): a failing call
      // records the platform errno in the calling Haskell thread's cell; a
      // successful call never touches it (no IoError is constructed then).
      // Publishing here covers every present and future throw site at once.
      publishErrno(errno);
      super(renderMessage(operation, path, errno, message), cause);
      this.operation = operation;
      this.path = path;
      this.errno = errno;
      this.detail = message == null || message.isEmpty() ? "IO error" : message;
    }

    /** Detail text (the part after {@code path: operation:}), for re-annotation. */
    String detail() {
      return detail;
    }

    /** GHC operation name, e.g. {@code "openFile"}. */
    public String operation() {
      return operation;
    }

    /** Target path as passed to open, or the empty string when unknown. */
    public String path() {
      return path;
    }

    /** POSIX errno (2 {@code ENOENT}, 13 {@code EACCES}, 9 {@code EBADF}, ...). */
    public int errno() {
      return errno;
    }

    /** Exception type line the top handler renders (mirrors the base IOError). */
    public static String ioErrorType() {
      return "ghc-internal:GHC.Internal.IO.Exception.IOError";
    }

    /** Haskell-style report: {@code path: operation: message (errno=N)}. */
    public String toReport() {
      return getMessage();
    }

    private static String renderMessage(String operation, String path, int errno, String message) {
      String who = path == null || path.isEmpty() ? "<handle>" : path;
      String what = operation == null || operation.isEmpty() ? "IO" : operation;
      String why = message == null || message.isEmpty() ? "IO error" : message;
      // The GHC EOF error carries errno 0 and renders with no errno suffix
      // (<path>: hWaitForInput: end of file, hReady001); every other failure
      // keeps the (<strerror>; errno=N) suffix.
      if (errno == 0) {
        return who + ": " + what + ": " + why;
      }
      return who + ": " + what + ": " + why + " (" + strerror(errno) + "; errno=" + errno + ")";
    }
  }

  /** No such file or directory. */
  public static final int ENOENT = 2;
  /** Permission denied. */
  public static final int EACCES = 13;
  /** Bad file descriptor (also used for use-after-close, like native GHC). */
  public static final int EBADF = 9;
  /** File exists. */
  public static final int EEXIST = 17;
  /** Invalid argument. */
  public static final int EINVAL = 22;
  /** Is a directory. */
  public static final int EISDIR = 21;
  /** Not a directory. */
  public static final int ENOTDIR = 20;
  /** Input/output error. */
  public static final int EIO = 5;
  /** No space left on device. */
  public static final int ENOSPC = 28;
  /** Broken pipe. */
  public static final int EPIPE = 32;
  /** Illegal seek (29 on Linux and Darwin). */
  public static final int ESPIPE = 29;
  /** Resource busy: GHC {@code ResourceBusy} ("file is locked"). */
  public static final int EBUSY = 16;
  /** Illegal byte sequence: 92 on Darwin, 84 on Linux (IconvOps precedent). */
  public static final int EILSEQ = eilseq();

  private static int eilseq() {
    return System.getProperty("os.name", "").startsWith("Mac") ? 92 : 84;
  }

  /** One open handle: the channel plus its declared mode bits. */
  public static final class Handle implements AutoCloseable {
    private final int id;
    private final String path;
    private final Mode mode;
    private final boolean binary;

    private Handle(int id, String path, Mode mode, boolean binary) {
      this.id = id;
      this.path = path;
      this.mode = mode;
      this.binary = binary;
    }

    /** Stable table id (never reused while observable). */
    public int id() {
      return id;
    }

    /** Target path as passed to open. */
    public String path() {
      return path;
    }

    /** Open mode. */
    public Mode mode() {
      return mode;
    }

    /** True for binary (untranslated) handles. */
    public boolean binary() {
      return binary;
    }

    /**
     * Idempotent close: repeated calls are silent no-ops and never fail.
     * A genuine channel-close failure throws {@link IoError}.
     */
    @Override
    public void close() throws IoError {
      WithFileIoOps.close(this);
    }
  }

  /** The {@code use} leg of the bracket: receives the open handle. */
  public interface HandleUse<T> {
    T apply(Handle handle) throws Exception;
  }

  private static final ConcurrentHashMap<Integer, Entry> HANDLES = new ConcurrentHashMap<>();
  private static final AtomicInteger NEXT_ID = new AtomicInteger(1);

  /*
   * Note [WithFile GHC locking and duplication]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * GHC's mkFD locks every regular file: exclusive for any mode but
   * ReadMode, shared for ReadMode ({@code lockFile}); a conflicting open
   * fails {@code ResourceBusy} ("file is locked") before any truncation
   * (openFile005/007). The lock is therefore taken before the channel
   * opens and released by close (release first, #7646 discipline).
   * Keys are real paths so spellings of one inode share one lock.
   * duplicateTo mirrors dup2: the target adopts the source's entry
   * state and a refcounted hold (never a fresh conflicting lock), and
   * closing the source afterwards leaves the target usable.
   */

  private static final Object LOCK_MUTEX = new Object();
  private static final ConcurrentHashMap<Object, int[]> FILE_LOCKS = new ConcurrentHashMap<>();

  private static Object lockKeyFor(String clean) {
    try {
      Path abs = Path.of(clean).toAbsolutePath().normalize();
      try {
        return abs.toRealPath().toString();
      } catch (IOException | RuntimeException e) {
        Path parent = abs.getParent();
        if (parent == null) {
          return abs.toString();
        }
        try {
          return parent.toRealPath().resolve(abs.getFileName()).toString();
        } catch (IOException | RuntimeException e2) {
          return abs.toString();
        }
      }
    } catch (RuntimeException e) {
      return clean;
    }
  }

  /** Caller holds LOCK_MUTEX. Returns false on a GHC locking conflict. */
  private static boolean tryLockLocked(Object key, boolean forWriting) {
    int[] counts = FILE_LOCKS.get(key);
    int readers = counts == null ? 0 : counts[0];
    int writers = counts == null ? 0 : counts[1];
    if (forWriting ? (readers + writers > 0) : (writers > 0)) {
      return false;
    }
    if (counts == null) {
      counts = new int[2];
      FILE_LOCKS.put(key, counts);
    }
    counts[forWriting ? 1 : 0]++;
    return true;
  }

  /** Caller holds LOCK_MUTEX. Unconditional refcount (duplicateTo). */
  private static void addLockRefLocked(Object key, boolean forWriting) {
    int[] counts = FILE_LOCKS.get(key);
    if (counts == null) {
      counts = new int[2];
      FILE_LOCKS.put(key, counts);
    }
    counts[forWriting ? 1 : 0]++;
  }

  /** Caller holds LOCK_MUTEX. */
  private static void releaseLockKeyLocked(Object key, boolean forWriting) {
    int[] counts = FILE_LOCKS.get(key);
    if (counts == null) {
      return;
    }
    int idx = forWriting ? 1 : 0;
    if (counts[idx] > 0) {
      counts[idx]--;
    }
    if (counts[0] == 0 && counts[1] == 0) {
      FILE_LOCKS.remove(key, counts);
    }
  }

  /** Caller holds LOCK_MUTEX. */
  private static void releaseLockLocked(Entry entry) {
    if (!entry.lockHeld || entry.lockKey == null) {
      return;
    }
    entry.lockHeld = false;
    releaseLockKeyLocked(entry.lockKey, entry.lockForWriting);
  }

  private static void releaseLock(Entry entry) {
    synchronized (LOCK_MUTEX) {
      releaseLockLocked(entry);
    }
  }

  private static void releaseLockKey(Object key, boolean forWriting) {
    synchronized (LOCK_MUTEX) {
      releaseLockKeyLocked(key, forWriting);
    }
  }

  /*
   * Note [WithFile shared open description]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * duplicateTo mirrors dup2: source and target share ONE open file
   * description (same FileChannel object, hence one offset and no
   * reopen). holds (guarded by LOCK_MUTEX) counts the entries sharing
   * the channel; the channel closes only when the last entry closes.
   * Reopening instead would copy the offset once (later writes through
   * the source would be overwritten by the target), block forever
   * reopening a FIFO, and fail after the path was unlinked.
   */

  private static final class SharedChannel {
    final FileChannel channel;
    int holds = 1;

    SharedChannel(FileChannel channel) {
      this.channel = channel;
    }
  }

  private static final class Entry {
    // Volatile (not final) so duplicateTo can re-point a target entry at
    // the source's open description, mirroring dup2 (see the method).
    volatile FileChannel channel;
    volatile SharedChannel shared;
    volatile String path;
    volatile Mode mode;
    volatile boolean binary;
    volatile boolean blocking;
    volatile BufferMode buffering;
    volatile long bufferChunkSize;
    volatile boolean closed;
    Object lockKey;
    boolean lockForWriting;
    boolean lockHeld;
    // One-byte peek from isEof on a non-seekable channel (see Note
    // [WithFile isEof on non-seekable channels]); drained first by readAll.
    byte peeked;
    boolean hasPeeked;
    // Helper-thread peek for ready() on a non-seekable channel (hReady002):
    // FileChannel has no non-blocking mode and no public fd, so a daemon
    // thread owns the blocking one-byte read; ready() bounded-joins it
    // (prompt False when still pending) while readAll/isEof await it.
    // peekState: 0 none, 1 pending, 2 data (peeked set), 3 EOF, 4 error.
    volatile Thread peekThread;
    volatile int peekState;
    volatile Throwable peekError;
    volatile boolean peekEof;

    Entry(FileChannel channel, String path, Mode mode, boolean binary, boolean blocking) {
      this.channel = channel;
      this.path = path;
      this.mode = mode;
      this.binary = binary;
      this.blocking = blocking;
      this.buffering = BufferMode.BLOCK_BUFFERING;
    }
  }

  /**
   * Parse a GHC {@code IOMode} spelling. Accepts the constructor names
   * ({@code ReadMode}, {@code WriteMode}, {@code AppendMode}, {@code
   * ReadWriteMode}, case-insensitive) and the short spellings ({@code r},
   * {@code w}, {@code a}, {@code r+}). Anything else fails closed with
   * {@link IoError}/{@code EINVAL} (never {@code IllegalArgumentException}).
   */
  public static Mode parseMode(String mode) throws IoError {
    return parseMode(mode, "openFile");
  }

  /** {@link #parseMode(String)} under a caller operation name (bracket routes). */
  public static Mode parseMode(String mode, String operation) throws IoError {
    if (mode == null) {
      throw new IoError(operation, "", EINVAL, "null IOMode", null);
    }
    String m = mode.trim();
    if (m.equalsIgnoreCase("ReadMode") || m.equals("r")) {
      return Mode.READ;
    }
    if (m.equalsIgnoreCase("WriteMode") || m.equals("w")) {
      return Mode.WRITE;
    }
    if (m.equalsIgnoreCase("AppendMode") || m.equals("a")) {
      return Mode.APPEND;
    }
    if (m.equalsIgnoreCase("ReadWriteMode") || m.equals("r+")) {
      return Mode.READ_WRITE;
    }
    throw new IoError(operation, "", EINVAL, "unknown IOMode: " + mode, null);
  }

  /**
   * Open a handle: text mode ({@code binary == false}), caller-chosen
   * blocking flag. Never returns a half-open handle: a channel-open
   * failure removes the table entry before throwing.
   */
  public static Handle open(String path, String mode, boolean binary, boolean blocking)
      throws IoError {
    return open(path, parseMode(mode), binary, blocking);
  }

  /** Open a handle with a parsed mode. */
  public static Handle open(String path, Mode mode, boolean binary, boolean blocking)
      throws IoError {
    String clean = checkedPath(path, "openFile");
    if (mode == null) {
      throw new IoError("openFile", clean, EINVAL, "null IOMode", null);
    }
    int id = NEXT_ID.getAndIncrement();
    if (id <= 0) {
      throw new IoError("openFile", clean, EINVAL, "handle table exhausted", null);
    }
    // GHC mkFD refuses directories before locking (openFile003: the
    // ReadMode spelling keeps mkFD's lowercase detail, the others ride
    // the open syscall's EISDIR). Lock next, before any truncation
    // (openFile007), so a refused open never touches the file.
    Path target = Path.of(clean);
    boolean isDir;
    try {
      isDir = Files.isDirectory(target);
    } catch (RuntimeException e) {
      isDir = false;
    }
    if (isDir) {
      throw new IoError("openFile", clean, EISDIR,
          mode == Mode.READ ? "is a directory" : "Is a directory", null);
    }
    Object lockKey = lockKeyFor(clean);
    boolean forWriting = mode != Mode.READ;
    synchronized (LOCK_MUTEX) {
      if (!tryLockLocked(lockKey, forWriting)) {
        throw new IoError("openFile", clean, EBUSY, "file is locked", null);
      }
    }
    FileChannel channel;
    try {
      channel = FileChannel.open(target, openOptions(mode));
    } catch (IoError e) {
      releaseLockKey(lockKey, forWriting);
      throw e;
    } catch (NoSuchFileException e) {
      releaseLockKey(lockKey, forWriting);
      throw new IoError("openFile", clean, ENOENT, "does not exist", e);
    } catch (AccessDeniedException e) {
      releaseLockKey(lockKey, forWriting);
      throw new IoError("openFile", clean, EACCES, "permission denied", e);
    } catch (FileAlreadyExistsException e) {
      releaseLockKey(lockKey, forWriting);
      throw new IoError("openFile", clean, EEXIST, "file already exists", e);
    } catch (NotDirectoryException e) {
      releaseLockKey(lockKey, forWriting);
      throw new IoError("openFile", clean, ENOTDIR, "not a directory", e);
    } catch (IOException e) {
      releaseLockKey(lockKey, forWriting);
      throw new IoError("openFile", clean, errnoFor(e), e.getMessage(), e);
    } catch (RuntimeException e) {
      releaseLockKey(lockKey, forWriting);
      throw new IoError("openFile", clean, errnoFor(e), e.getMessage(), e);
    } catch (Error e) {
      // w275-s3d: an Error from the channel open (linkage/OOM) must not
      // leak the GHC file lock taken above; release, then rethrow as-is.
      releaseLockKey(lockKey, forWriting);
      throw e;
    }
    Entry entry = new Entry(channel, clean, mode, binary, blocking);
    entry.shared = new SharedChannel(channel);
    entry.lockKey = lockKey;
    entry.lockForWriting = forWriting;
    entry.lockHeld = true;
    HANDLES.put(id, entry);
    return new Handle(id, clean, mode, binary);
  }

  /**
   * Idempotent close: closing an already-closed or unknown handle is a
   * silent no-op (bracket cleanup must never fail). A genuine channel
   * failure throws {@link IoError}.
   */
  public static void close(Handle handle) throws IoError {
    if (handle == null) {
      throw new IoError("hClose", "", EINVAL, "null handle", null);
    }
    Entry entry = HANDLES.remove(handle.id);
    if (entry == null) {
      return;
    }
    entry.closed = true;
    // Release the GHC file lock first (#7646), then close the channel --
    // unless a duplicateTo sibling still shares the open description:
    // the last holder closes the channel (see Note [WithFile shared
    // open description]).
    releaseLock(entry);
    SharedChannel shared = entry.shared;
    boolean last;
    synchronized (LOCK_MUTEX) {
      last = shared == null || --shared.holds <= 0;
    }
    if (!last) {
      return;
    }
    try {
      entry.channel.close();
    } catch (IOException e) {
      throw new IoError("hClose", entry.path, errnoFor(e), e.getMessage(), e);
    } catch (RuntimeException e) {
      throw new IoError("hClose", entry.path, errnoFor(e), e.getMessage(), e);
    }
  }

  /** Flush buffered output; fails closed with {@link IoError} on a closed handle. */
  public static void flush(Handle handle) throws IoError {
    Entry entry = liveEntry(handle, "hFlush");
    try {
      entry.channel.force(false);
    } catch (IOException e) {
      throw new IoError("hFlush", entry.path, errnoFor(e), e.getMessage(), e);
    } catch (RuntimeException e) {
      throw new IoError("hFlush", entry.path, errnoFor(e), e.getMessage(), e);
    }
  }

  /** Read bytes from the current position to end-of-file. */
  public static byte[] readAll(Handle handle) throws IoError {
    Entry entry = liveEntry(handle, "hGetContents");
    if (entry.mode == Mode.WRITE || entry.mode == Mode.APPEND) {
      throw new IoError("hGetContents", entry.path, EBADF, "handle is not readable", null);
    }
    awaitPeek(entry, "hGetContents");
    try {
      // Read until EOF, never from a size snapshot: a non-regular channel
      // (FIFO/pipe/device — the blocking-FD lane) reports size 0 while
      // bytes are still arriving, and a growing regular file outruns its
      // snapshot. EOF is the read return -1 only.
      java.io.ByteArrayOutputStream collected = new java.io.ByteArrayOutputStream();
      if (entry.hasPeeked) {
        collected.write(entry.peeked);
        entry.hasPeeked = false;
      }
      ByteBuffer chunk = ByteBuffer.allocate(8192);
      while (true) {
        chunk.clear();
        int n = entry.channel.read(chunk);
        if (n < 0) {
          break;
        }
        if (n == 0) {
          continue;
        }
        if (collected.size() + n > Integer.MAX_VALUE) {
          throw new IoError("hGetContents", entry.path, EINVAL, "file too large", null);
        }
        collected.write(chunk.array(), 0, n);
      }
      return collected.toByteArray();
    } catch (IoError e) {
      throw e;
    } catch (IOException e) {
      throw new IoError("hGetContents", entry.path, errnoFor(e), e.getMessage(), e);
    } catch (RuntimeException e) {
      throw new IoError("hGetContents", entry.path, errnoFor(e), e.getMessage(), e);
    }
  }

  /**
   * Read the whole file and apply the handle's newline translation.
   * The UTF-8 decode is strict (REPORT, never REPLACE): malformed
   * bytes refuse closed with an {@code EILSEQ} {@link IoError}
   * instead of silently materializing U+FFFD, which would hide the
   * decoding error from the Haskell reader (the w294 decodingerror
   * shape; CStringOps/IconvOps strict-decode precedent).
   */
  public static String readAllText(Handle handle) throws IoError {
    Entry entry = liveEntry(handle, "hGetContents");
    byte[] raw = readAll(handle);
    String text;
    try {
      text = StandardCharsets.UTF_8.newDecoder()
          .onMalformedInput(java.nio.charset.CodingErrorAction.REPORT)
          .onUnmappableCharacter(java.nio.charset.CodingErrorAction.REPORT)
          .decode(java.nio.ByteBuffer.wrap(raw))
          .toString();
    } catch (java.nio.charset.CharacterCodingException e) {
      throw new IoError("hGetContents", entry.path, EILSEQ, "invalid byte sequence", e);
    }
    return translateForRead(text, entry.binary);
  }

  /** Write bytes at the current position. */
  public static void writeAll(Handle handle, byte[] bytes) throws IoError {
    Entry entry = liveEntry(handle, "hPutStr");
    if (entry.mode == Mode.READ) {
      throw new IoError("hPutStr", entry.path, EBADF, "handle is not writable", null);
    }
    if (bytes == null) {
      throw new IoError("hPutStr", entry.path, EINVAL, "null bytes", null);
    }
    try {
      ByteBuffer buffer = ByteBuffer.wrap(bytes);
      while (buffer.hasRemaining()) {
        entry.channel.write(buffer);
      }
    } catch (IOException e) {
      throw new IoError("hPutStr", entry.path, errnoFor(e), e.getMessage(), e);
    } catch (RuntimeException e) {
      throw new IoError("hPutStr", entry.path, errnoFor(e), e.getMessage(), e);
    }
  }

  /** Write text applying the handle's newline translation. */
  public static void writeAllText(Handle handle, String text) throws IoError {
    Entry entry = liveEntry(handle, "hPutStr");
    if (text == null) {
      throw new IoError("hPutStr", entry.path, EINVAL, "null text", null);
    }
    String translated = translateForWrite(text, entry.binary);
    byte[] encoded;
    try {
      java.nio.ByteBuffer buf = StandardCharsets.UTF_8.newEncoder()
          .onMalformedInput(java.nio.charset.CodingErrorAction.REPORT)
          .onUnmappableCharacter(java.nio.charset.CodingErrorAction.REPORT)
          .encode(java.nio.CharBuffer.wrap(translated));
      encoded = new byte[buf.remaining()];
      buf.get(encoded);
    } catch (java.nio.charset.CharacterCodingException e) {
      // Unpaired surrogates have no UTF-8 encoding; refuse closed
      // like the strict read side instead of writing replacements.
      throw new IoError("hPutStr", entry.path, EILSEQ, "invalid byte sequence", e);
    }
    writeAll(handle, encoded);
  }

  /** Set the handle's declared blocking flag (recorded intent; see class note). */
  public static void setBlocking(Handle handle, boolean blocking) throws IoError {
    Entry entry = liveEntry(handle, "hSetBuffering");
    entry.blocking = blocking;
  }

  /** Query the handle's declared blocking flag. */
  public static boolean isBlocking(Handle handle) throws IoError {
    return liveEntry(handle, "hGetBuffering").blocking;
  }

  /**
   * Parse a GHC {@code SeekMode} spelling ({@code AbsoluteSeek},
   * {@code RelativeSeek}, {@code SeekFromEnd}). Anything else fails closed
   * with {@link IoError}/{@code EINVAL}.
   */
  public static SeekMode parseSeekMode(String mode) throws IoError {
    if (mode == null) {
      throw new IoError("hSeek", "", EINVAL, "null seek mode", null);
    }
    String m = mode.trim();
    if (m.equalsIgnoreCase("AbsoluteSeek")) {
      return SeekMode.ABSOLUTE;
    }
    if (m.equalsIgnoreCase("RelativeSeek")) {
      return SeekMode.RELATIVE;
    }
    if (m.equalsIgnoreCase("SeekFromEnd")) {
      return SeekMode.FROM_END;
    }
    throw new IoError("hSeek", "", EINVAL, "unknown SeekMode: " + mode, null);
  }

  /**
   * Parse a GHC {@code BufferMode} spelling ({@code NoBuffering},
   * {@code LineBuffering}, {@code BlockBuffering}). Anything else fails
   * closed with {@link IoError}/{@code EINVAL}.
   */
  public static BufferMode parseBufferMode(String mode) throws IoError {
    if (mode == null) {
      throw new IoError("hSetBuffering", "", EINVAL, "null BufferMode", null);
    }
    String m = mode.trim();
    if (m.equalsIgnoreCase("NoBuffering")) {
      return BufferMode.NO_BUFFERING;
    }
    if (m.equalsIgnoreCase("LineBuffering")) {
      return BufferMode.LINE_BUFFERING;
    }
    if (m.equalsIgnoreCase("BlockBuffering")) {
      return BufferMode.BLOCK_BUFFERING;
    }
    throw new IoError("hSetBuffering", "", EINVAL, "unknown BufferMode: " + mode, null);
  }

  /**
   * Reposition a handle (GHC {@code hSeek}). A negative target faults
   * closed with {@code EINVAL}; a closed handle with {@code EBADF}; a
   * channel-level failure with its mapped errno (a channel closed under a
   * live handle reports {@code EBADF} via {@link #errnoFor}, never
   * {@code EIO}).
   */
  public static void seek(Handle handle, SeekMode whence, long offset) throws IoError {
    Entry entry = liveEntry(handle, "hSeek");
    if (whence == null) {
      throw new IoError("hSeek", entry.path, EINVAL, "null seek mode", null);
    }
    // GHC AppendHandle is never seekable (hSeek004); the channel would
    // silently ignore the position, so refuse exactly like hSeek does.
    if (entry.mode == Mode.APPEND) {
      throw new IoError("hSeek", entry.path, ESPIPE, "handle is not seekable", null);
    }
    try {
      long target;
      switch (whence) {
        case ABSOLUTE -> target = offset;
        case RELATIVE -> target = Math.addExact(entry.channel.position(), offset);
        case FROM_END -> target = Math.addExact(entry.channel.size(), offset);
        default -> throw new IoError("hSeek", entry.path, EINVAL, "unknown seek mode", null);
      }
      if (target < 0) {
        throw new IoError("hSeek", entry.path, EINVAL, "negative seek position", null);
      }
      entry.channel.position(target);
      // A successful seek discards buffered read state (GHC flushes the
      // char/byte buffers), including any isEof peek byte. Detach a
      // pending ready() peek thread too (w275-s3d): its read raced the
      // repositioning, and the publication guard in runPeek keeps its
      // stale byte/EOF verdict from materializing after the seek.
      synchronized (entry) {
        entry.peekThread = null;
        entry.peekState = 0;
        entry.peekError = null;
        entry.hasPeeked = false;
        entry.peekEof = false;
      }
    } catch (IoError e) {
      throw e;
    } catch (ArithmeticException | IllegalArgumentException e) {
      throw new IoError("hSeek", entry.path, EINVAL, e.getMessage(), e);
    } catch (IOException e) {
      throw new IoError("hSeek", entry.path, errnoFor(e), e.getMessage(), e);
    } catch (RuntimeException e) {
      throw new IoError("hSeek", entry.path, errnoFor(e), e.getMessage(), e);
    }
  }

  /**
   * Seekability probe (GHC {@code hIsSeekable}): append handles are
   * never seekable; other handles probe the channel position (a
   * non-seekable channel answers {@code false}, like the native
   * RegularFile/RawDevice test). Closed handles refuse with EBADF.
   */
  public static boolean isSeekable(Handle handle) throws IoError {
    Entry entry = liveEntry(handle, "hIsSeekable");
    if (entry.mode == Mode.APPEND) {
      return false;
    }
    try {
      entry.channel.position();
      return true;
    } catch (IOException e) {
      if (errnoFor(e) == ESPIPE) {
        return false;
      }
      throw new IoError("hIsSeekable", entry.path, errnoFor(e), e.getMessage(), e);
    } catch (RuntimeException e) {
      throw new IoError("hIsSeekable", entry.path, errnoFor(e), e.getMessage(), e);
    }
  }

  /**
   * Current handle offset (GHC {@code hTell}); fails closed on a closed
   * handle. Append handles are never seekable (GHC {@code hGetPosn}
   * refuses "handle is not seekable"), so tell refuses ESPIPE there
   * instead of leaking the channel's raw append position.
   */
  public static long tell(Handle handle) throws IoError {
    Entry entry = liveEntry(handle, "hTell");
    if (entry.mode == Mode.APPEND) {
      throw new IoError("hTell", entry.path, ESPIPE, "handle is not seekable", null);
    }
    try {
      return entry.channel.position();
    } catch (IOException e) {
      throw new IoError("hTell", entry.path, errnoFor(e), e.getMessage(), e);
    } catch (RuntimeException e) {
      throw new IoError("hTell", entry.path, errnoFor(e), e.getMessage(), e);
    }
  }

  /**
   * File size in bytes (GHC {@code hFileSize}); valid in any open mode
   * on a regular file. Native GHC refuses non-regular files
   * ({@code inappropriate type (not a regular file)}: its seek-to-end
   * size probe cannot run), while {@code FileChannel.size()} answers
   * a silent 0 from fstat for a FIFO/pipe. Probe seekability with
   * {@code position()} first (the {@code isEof} discriminator) and
   * refuse with {@code ESPIPE} on a non-seekable channel instead of
   * publishing the bogus zero.
   */
  public static long fileSize(Handle handle) throws IoError {
    Entry entry = liveEntry(handle, "hFileSize");
    try {
      entry.channel.position();
    } catch (IOException e) {
      if (errnoFor(e) == ESPIPE) {
        throw new IoError(
            "hFileSize", entry.path, ESPIPE, "inappropriate type (not a regular file)", e);
      }
      throw new IoError("hFileSize", entry.path, errnoFor(e), e.getMessage(), e);
    } catch (RuntimeException e) {
      throw new IoError("hFileSize", entry.path, errnoFor(e), e.getMessage(), e);
    }
    try {
      return entry.channel.size();
    } catch (IOException e) {
      throw new IoError("hFileSize", entry.path, errnoFor(e), e.getMessage(), e);
    } catch (RuntimeException e) {
      throw new IoError("hFileSize", entry.path, errnoFor(e), e.getMessage(), e);
    }
  }

  /**
   * End-of-file probe (GHC {@code hIsEOF}): true when the position has
   * reached the size. Requires a readable handle, like {@code hGetContents};
   * write-only handles refuse with {@code EBADF}.
   */
  public static boolean isEof(Handle handle) throws IoError {
    Entry entry = liveEntry(handle, "hIsEOF");
    if (entry.mode == Mode.WRITE || entry.mode == Mode.APPEND) {
      throw new IoError("hIsEOF", entry.path, EBADF, "handle is not readable", null);
    }
    // Note [WithFile isEof on non-seekable channels]
    // ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    // The position/size fast path only exists on seekable channels: a
    // FIFO/pipe/socket FileChannel reports size 0 and its position()
    // throws "Illegal seek", which used to escape here as a raw EIO
    // IoError (the withFileBlocking lane's blocking-FD shape). For a
    // non-seekable channel, peek one byte (exactly what native GHC's
    // hIsEOF does) and hold it in the entry's pushback slot for the
    // next readAll; EOF is the peek read returning -1.
    if (entry.peekThread != null) {
      // A ready() peek is pending: hIsEOF blocks for input like GHC, so
      // await it (materializes hasPeeked/peekEof) instead of racing it.
      awaitPeek(entry, "hIsEOF");
    }
    if (entry.hasPeeked) {
      return false;
    }
    if (entry.peekEof) {
      return true;
    }
    try {
      return entry.channel.position() >= entry.channel.size();
    } catch (IOException e) {
      if (errnoFor(e) != ESPIPE) {
        throw new IoError("hIsEOF", entry.path, errnoFor(e), e.getMessage(), e);
      }
      try {
        ByteBuffer one = ByteBuffer.allocate(1);
        int n = entry.channel.read(one);
        if (n < 0) {
          return true;
        }
        if (n == 0) {
          return false;
        }
        one.flip();
        entry.peeked = one.get();
        entry.hasPeeked = true;
        return false;
      } catch (IOException peekFailure) {
        throw new IoError("hIsEOF", entry.path, errnoFor(peekFailure), peekFailure.getMessage(), peekFailure);
      } catch (RuntimeException peekFailure) {
        throw new IoError("hIsEOF", entry.path, errnoFor(peekFailure), peekFailure.getMessage(), peekFailure);
      }
    } catch (RuntimeException e) {
      throw new IoError("hIsEOF", entry.path, errnoFor(e), e.getMessage(), e);
    }
  }

  /** Set the handle's buffering mode (GHC {@code hSetBuffering}). */
  public static void setBuffering(Handle handle, BufferMode mode) throws IoError {
    setBuffering(handle, mode, 0L);
  }

  /**
   * Set buffering with an explicit block size (GHC
   * {@code BlockBuffering (Just n)}; {@code chunkSize == 0} is
   * {@code BlockBuffering Nothing}). GHC refuses {@code n <= 0} as an
   * illegal operation (hSetBuffering003); this lane refuses any
   * negative size with EINVAL and records the size only for block
   * buffering. Writes go straight to the channel in this lane, so
   * there is no pending write buffer to flush on a mode switch.
   */
  public static void setBuffering(Handle handle, BufferMode mode, long chunkSize)
      throws IoError {
    Entry entry = liveEntry(handle, "hSetBuffering");
    if (mode == null) {
      throw new IoError("hSetBuffering", entry.path, EINVAL, "null BufferMode", null);
    }
    if (chunkSize < 0L) {
      throw new IoError("hSetBuffering", entry.path, EINVAL,
          "invalid buffer size: " + chunkSize, null);
    }
    entry.buffering = mode;
    entry.bufferChunkSize = mode == BufferMode.BLOCK_BUFFERING ? chunkSize : 0L;
  }

  /** Query the handle's buffering mode (files default to block buffering). */
  public static BufferMode getBuffering(Handle handle) throws IoError {
    return liveEntry(handle, "hGetBuffering").buffering;
  }

  /** Block-buffer chunk size (0 = {@code BlockBuffering Nothing}). */
  public static long getBufferChunkSize(Handle handle) throws IoError {
    return liveEntry(handle, "hGetBuffering").bufferChunkSize;
  }

  /** Start the single daemon peek thread for a non-seekable entry (idempotent). */
  private static void ensurePeekThread(Entry entry) {
    if (entry.peekThread != null) {
      return;
    }
    synchronized (entry) {
      if (entry.peekThread != null) {
        return;
      }
      entry.peekState = 1;
      entry.peekError = null;
      Thread t = new Thread(() -> runPeek(entry), "ghcjvm-rts-peek");
      t.setDaemon(true);
      entry.peekThread = t;
      t.start();
    }
  }

  /** Blocking one-byte read owning the peek publication (see Entry note). */
  private static void runPeek(Entry entry) {
    try {
      ByteBuffer one = ByteBuffer.allocate(1);
      int n;
      do {
        one.clear();
        n = entry.channel.read(one);
      } while (n == 0);
      // w275-s3d publication guard: a seek/close that detached this
      // thread (peekThread no longer this thread) wins; drop the stale
      // verdict instead of publishing it into the repositioned entry.
      if (entry.peekThread != Thread.currentThread()) {
        return;
      }
      if (n < 0) {
        entry.peekState = 3;
      } else {
        one.flip();
        entry.peeked = one.get();
        entry.peekState = 2;
      }
    } catch (Throwable failure) {
      if (entry.peekThread == Thread.currentThread()) {
        entry.peekError = failure;
        entry.peekState = 4;
      }
    }
  }

  /** Join a pending peek and materialize hasPeeked/peekEof from its verdict. */
  private static void awaitPeek(Entry entry, String operation) throws IoError {
    Thread t = entry.peekThread;
    if (t == null) {
      return;
    }
    try {
      t.join();
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      throw new IoError(operation, entry.path, EIO, "interrupted awaiting peek", e);
    }
    if (entry.peekState == 2) {
      entry.hasPeeked = true;
    } else if (entry.peekState == 3) {
      entry.peekEof = true;
    } else if (entry.peekState == 4) {
      Throwable failure = entry.peekError;
      entry.peekThread = null;
      entry.peekState = 0;
      entry.peekError = null;
      throw new IoError(operation, entry.path, errnoFor(failure),
          failure == null ? null : failure.getMessage(), failure);
    }
    entry.peekThread = null;
    entry.peekState = 0;
  }

  /**
   * Readiness probe (GHC {@code hReady} / {@code hWaitForInput h 0}):
   * true when a peeked byte is buffered or unread input remains.
   * Requires a readable handle; write-only handles refuse with EBADF
   * and closed handles with EBADF. On a non-seekable channel the probe
   * peeks one byte (held for the next read, as in {@link #isEof});
   * regular files answer from position/size without consuming input,
   * and EOF answers false.
   */
  public static boolean ready(Handle handle) throws IoError {
    Entry entry = liveEntry(handle, "hReady");
    if (entry.mode == Mode.WRITE || entry.mode == Mode.APPEND) {
      throw new IoError("hReady", entry.path, EBADF, "handle is not readable", null);
    }
    if (entry.hasPeeked) {
      return true;
    }
    if (entry.peekEof) {
      return false;
    }
    try {
      return entry.channel.position() < entry.channel.size();
    } catch (IOException e) {
      if (errnoFor(e) != ESPIPE) {
        throw new IoError("hReady", entry.path, errnoFor(e), e.getMessage(), e);
      }
      // hReady002: a zero-timeout poll must answer prompt False on empty
      // input, never block in the peek read (bug #4078 shape). The daemon
      // peek thread owns the blocking read; a bounded join grace lets
      // already-arrived input surface, a still-pending peek is not-ready.
      ensurePeekThread(entry);
      Thread t = entry.peekThread;
      try {
        t.join(50L);
      } catch (InterruptedException interrupted) {
        Thread.currentThread().interrupt();
        return false;
      }
      if (entry.peekState == 2) {
        entry.hasPeeked = true;
        return true;
      }
      if (entry.peekState == 3) {
        entry.peekEof = true;
        return false;
      }
      if (entry.peekState == 4) {
        Throwable failure = entry.peekError;
        awaitPeek(entry, "hReady");
        throw new IoError("hReady", entry.path, errnoFor(failure),
            failure == null ? null : failure.getMessage(), failure);
      }
      return false;
    } catch (RuntimeException e) {
      throw new IoError("hReady", entry.path, errnoFor(e), e.getMessage(), e);
    }
  }

  /*
   * Note [Timed hWaitForInput accuracy and EOF]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * {@link #ready} is the zero-timeout poll primitive (prompt False on an
   * empty pipe, prompt False at EOF: the w273 contract). GHC's
   * {@code hWaitForInput h msec} (and {@code hReady = hWaitForInput h 0})
   * is stricter in both directions: it never answers False before the
   * requested deadline has elapsed (the accurate-stdin test asserts the
   * measured wait is never shorter than specified), and at end of file it
   * throws the EOF IOError instead of answering False (hReady001: seek to
   * end, then hReady throws "hWaitForInput: end of file"). A negative
   * timeout waits indefinitely. The non-seekable leg joins the daemon peek
   * thread against a saturating nanoTime deadline: data arriving mid-wait
   * answers True with the byte held for the next read, and a completed
   * peek verdict of EOF throws. The EOF error carries errno 0 (GHC's
   * EOFError shape) and renders with no errno suffix.
   */

  /** Saturating {@code now + msecs} deadline in nanoseconds (never wraps). */
  private static long satDeadlineNanos(long msecs) {
    long now = System.nanoTime();
    try {
      return Math.addExact(now, Math.multiplyExact(msecs, 1_000_000L));
    } catch (ArithmeticException overflow) {
      return Long.MAX_VALUE;
    }
  }

  /** The GHC EOF exception for {@code hWaitForInput} (errno 0, no suffix). */
  static IoError eofError(String path) {
    return new IoError("hWaitForInput", path, 0, "end of file", null);
  }

  /**
   * Timed readiness wait (GHC {@code hWaitForInput}): true when input is
   * (or becomes) available within {@code msecs} (negative waits
   * indefinitely), false only once the deadline has elapsed, and the EOF
   * {@link IoError} at end of file. Write-only handles refuse EBADF.
   */
  public static boolean waitForInput(Handle handle, long msecs) throws IoError {
    Entry entry = liveEntry(handle, "hWaitForInput");
    if (entry.mode == Mode.WRITE || entry.mode == Mode.APPEND) {
      throw new IoError("hWaitForInput", entry.path, EBADF, "handle is not readable", null);
    }
    if (entry.hasPeeked) {
      return true;
    }
    if (entry.peekEof) {
      throw eofError(entry.path);
    }
    try {
      if (entry.channel.position() < entry.channel.size()) {
        return true;
      }
      throw eofError(entry.path);
    } catch (IoError e) {
      throw e;
    } catch (IOException e) {
      if (errnoFor(e) != ESPIPE) {
        throw new IoError("hWaitForInput", entry.path, errnoFor(e), e.getMessage(), e);
      }
      // Non-seekable channel: fall through to the timed peek below.
    } catch (RuntimeException e) {
      throw new IoError("hWaitForInput", entry.path, errnoFor(e), e.getMessage(), e);
    }
    ensurePeekThread(entry);
    Thread peek = entry.peekThread;
    long deadlineNanos = msecs < 0L ? Long.MAX_VALUE : satDeadlineNanos(msecs);
    for (;;) {
      int state = entry.peekState;
      if (state == 2) {
        entry.hasPeeked = true;
        entry.peekThread = null;
        entry.peekState = 0;
        entry.peekError = null;
        return true;
      }
      if (state == 3) {
        entry.peekEof = true;
        entry.peekThread = null;
        entry.peekState = 0;
        entry.peekError = null;
        throw eofError(entry.path);
      }
      if (state == 4) {
        Throwable failure = entry.peekError;
        entry.peekThread = null;
        entry.peekState = 0;
        entry.peekError = null;
        throw new IoError("hWaitForInput", entry.path, errnoFor(failure),
            failure == null ? null : failure.getMessage(), failure);
      }
      if (state == 0) {
        // Detached by a racing seek/close: re-raise from the live state.
        if (entry.closed) {
          throw new IoError("hWaitForInput", entry.path, EBADF, "handle is closed", null);
        }
        ensurePeekThread(entry);
        peek = entry.peekThread;
        continue;
      }
      // state == 1: peek pending. Never answer False before the deadline.
      if (msecs >= 0L) {
        long remaining = deadlineNanos - System.nanoTime();
        if (remaining <= 0L) {
          return false;
        }
        try {
          peek.join(remaining / 1_000_000L, (int) (remaining % 1_000_000L));
        } catch (InterruptedException interrupted) {
          Thread.currentThread().interrupt();
          throw new IoError("hWaitForInput", entry.path, EIO,
              "interrupted waiting for input", interrupted);
        }
      } else {
        try {
          peek.join();
        } catch (InterruptedException interrupted) {
          Thread.currentThread().interrupt();
          throw new IoError("hWaitForInput", entry.path, EIO,
              "interrupted waiting for input", interrupted);
        }
      }
      if (entry.peekThread != peek) {
        peek = entry.peekThread;
      }
    }
  }

  /**
   * Duplicate one handle onto another (GHC {@code hDuplicateTo}): the
   * target shares the source's open description -- the same channel,
   * hence the same offset, path, mode, binary and buffering -- under a
   * refcounted hold of the source's file lock (see Note [WithFile
   * shared open description]). No reopen happens, so duplicating a
   * FIFO never blocks and dup after unlink still works. The source
   * stays open and closing it leaves the target usable until the last
   * holder closes. A peeked byte/EOF verdict moves to the target (it
   * was already consumed from the shared channel). Duplicating a
   * handle onto itself is a no-op. Either handle closed refuses with
   * EBADF; a sole-owner close failure of the target's old channel
   * leaves the target untouched.
   */
  public static void duplicateTo(Handle src, Handle dst) throws IoError {
    Entry s = liveEntry(src, "hDuplicateTo");
    Entry d = liveEntry(dst, "hDuplicateTo");
    if (src.id == dst.id) {
      return;
    }
    // Materialize any pending ready() peek before moving peek state.
    awaitPeek(s, "hDuplicateTo");
    boolean srcWriting = s.mode != Mode.READ;
    // Release the target's old description first: a sole-owner close
    // may fail, and a failed dup must leave the target untouched (no
    // source lock ref added yet). A shared old channel just drops one
    // hold and cannot fail.
    SharedChannel oldShared = d.shared;
    boolean oldLast;
    synchronized (LOCK_MUTEX) {
      oldLast = oldShared == null || oldShared.holds <= 1;
      if (!oldLast) {
        oldShared.holds--;
      }
    }
    if (oldLast) {
      try {
        d.channel.close();
      } catch (IOException | RuntimeException e) {
        throw new IoError("hDuplicateTo", d.path, errnoFor(e), e.getMessage(), e);
      }
      if (oldShared != null) {
        synchronized (LOCK_MUTEX) {
          oldShared.holds--;
        }
      }
    }
    synchronized (LOCK_MUTEX) {
      addLockRefLocked(s.lockKey, srcWriting);
      releaseLockLocked(d);
      s.shared.holds++;
      d.shared = s.shared;
    }
    d.channel = s.channel;
    d.path = s.path;
    d.mode = s.mode;
    d.binary = s.binary;
    d.blocking = s.blocking;
    d.buffering = s.buffering;
    d.bufferChunkSize = s.bufferChunkSize;
    d.peeked = s.peeked;
    d.hasPeeked = s.hasPeeked;
    d.peekEof = s.peekEof;
    s.hasPeeked = false;
    s.peekEof = false;
    d.peekThread = null;
    d.peekState = 0;
    d.peekError = null;
    d.lockKey = s.lockKey;
    d.lockForWriting = srcWriting;
    d.lockHeld = true;
  }

  /**
   * Read-side newline translation: binary handles pass text through
   * unchanged; text handles map {@code CRLF} and lone {@code CR} to
   * {@code LF} (universal newlines).
   */
  public static String translateForRead(String text, boolean binary) {
    if (binary || text == null || text.isEmpty()) {
      return text;
    }
    StringBuilder out = new StringBuilder(text.length());
    int i = 0;
    while (i < text.length()) {
      char c = text.charAt(i);
      if (c == '\r') {
        out.append('\n');
        if (i + 1 < text.length() && text.charAt(i + 1) == '\n') {
          i += 2;
        } else {
          i += 1;
        }
      } else {
        out.append(c);
        i += 1;
      }
    }
    return out.toString();
  }

  /**
   * Write-side newline translation: binary handles pass text through
   * unchanged; text handles map {@code LF} (and pre-existing {@code CRLF},
   * without doubling) to {@code CRLF}.
   */
  public static String translateForWrite(String text, boolean binary) {
    if (binary || text == null || text.isEmpty()) {
      return text;
    }
    StringBuilder out = new StringBuilder(text.length() + 8);
    int i = 0;
    while (i < text.length()) {
      char c = text.charAt(i);
      if (c == '\r' && i + 1 < text.length() && text.charAt(i + 1) == '\n') {
        out.append("\r\n");
        i += 2;
      } else if (c == '\n') {
        out.append("\r\n");
        i += 1;
      } else if (c == '\r') {
        out.append("\r\n");
        i += 1;
      } else {
        out.append(c);
        i += 1;
      }
    }
    return out.toString();
  }

  /**
   * Bracket: open (text mode), run {@code use}, close exactly once. An
   * open failure never runs {@code use}. A {@code use} failure still
   * closes; a close failure there is suppressed onto the primary. A
   * close failure after a successful {@code use} is thrown.
   */
  public static <T> T withFile(String path, String mode, HandleUse<T> use) throws Exception {
    return bracket(path, parseMode(mode, "withFile"), false, false, "withFile", use);
  }

  /** Bracket with binary (untranslated) handles. */
  public static <T> T withBinaryFile(String path, String mode, HandleUse<T> use)
      throws Exception {
    return bracket(path, parseMode(mode, "withBinaryFile"), true, false, "withBinaryFile", use);
  }

  /** Bracket with the blocking flag set (the {@code withFileBlocking} route). */
  public static <T> T withFileBlocking(String path, String mode, HandleUse<T> use)
      throws Exception {
    return bracket(path, parseMode(mode, "withFileBlocking"), false, true, "withFileBlocking", use);
  }

  /** Bracket with explicit binary/blocking flags (shared implementation). */
  public static <T> T withFileEx(
      String path, String mode, boolean binary, boolean blocking, HandleUse<T> use)
      throws Exception {
    return bracket(path, parseMode(mode, "withFile"), binary, blocking, "withFile", use);
  }

  /*
   * Note [Bracket operation annotation]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Native {@code withFile}/{@code withBinaryFile}/{@code withFileBlocking}
   * annotate an open failure with the bracket operation itself
   * ({@code test.txt: withFile: does not exist (...)}, the pinned
   * {@code withFile001}/{@code withFileBlocking001} stderr), never
   * {@code openFile}. The bracket therefore re-annotates an open
   * {@link IoError} under its own operation name (same path, errno and
   * detail, cause preserved). A failure from the {@code use} action is
   * never re-annotated: {@code withBinaryFile002} pins the inner
   * {@code fail "test"} propagating as the bare inner exception
   * ({@code user error (test)}), so only the open leg is rewritten
   * (See Note [WithFile structured errors]).
   */
  private static IoError annotate(IoError failure, String operation) {
    return new IoError(operation, failure.path(), failure.errno(), failure.detail(), failure);
  }

  private static <T> T bracket(
      String path, Mode mode, boolean binary, boolean blocking, String operation,
      HandleUse<T> use)
      throws Exception {
    if (use == null) {
      throw new IoError(operation, path == null ? "" : path, EINVAL, "null use action", null);
    }
    Handle handle;
    try {
      handle = open(path, mode, binary, blocking);
    } catch (IoError openFailure) {
      // See Note [Bracket operation annotation].
      throw annotate(openFailure, operation);
    }
    Throwable primary = null;
    try {
      return use.apply(handle);
    } catch (Throwable t) {
      primary = t;
      throw t;
    } finally {
      try {
        close(handle);
      } catch (IoError closeFailure) {
        if (primary != null) {
          primary.addSuppressed(closeFailure);
        } else {
          throw closeFailure;
        }
      }
    }
  }

  /*
   * Note [DeviceErrno publish without a compile-time seam]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Every IoError records its errno in the calling Haskell thread's
   * DeviceErrno cell (the C rule: failure sets errno, success preserves
   * it). The publish is reflective and best-effort: this file must still
   * compile standalone under a bare javac of this file plus a probe (the
   * w256 triad does exactly that, with no --source-path), so it cannot
   * name DeviceErrno. When the full RTS is on the runtime classpath the
   * cell is present and every failure lands there (See Note [WithFile
   * structured errors]); when it is absent (a standalone probe) the
   * publish is a silent no-op and the structured IoError still carries
   * the code. The lookup is resolved once per process; failures are cold
   * paths, so no steady-state cost is paid.
   */

  /** Best-effort {@code DeviceErrno.set(errno)} (see the Note above). */
  private static void publishErrno(int errno) {
    try {
      java.lang.reflect.Method set = ErrnoPublish.SET;
      if (set != null) {
        set.invoke(null, errno);
      }
    } catch (ReflectiveOperationException | LinkageError | RuntimeException e) {
      // Best-effort only: the IoError itself is the report.
    }
  }

  /** One-time reflective resolution of the errno cell (see the Note above). */
  private static final class ErrnoPublish {
    static final java.lang.reflect.Method SET = resolve();

    private static java.lang.reflect.Method resolve() {
      try {
        return Class.forName("ghcjvm.rts.DeviceErrno").getMethod("set", int.class);
      } catch (ReflectiveOperationException | LinkageError | SecurityException e) {
        return null;
      }
    }
  }

  /**
   * Map a failure to its POSIX errno for the structured report (and the
   * DeviceErrno cell, via {@link #publishErrno}). Class checks come first; the message table
   * mirrors {@code DeviceWrite.errnoFor} over the C-locale strerror text
   * (the JVM never sets {@code LC_MESSAGES}, so it is English on every
   * host locale). EPIPE is the one errno with a silent-exit side effect in
   * GHC's TopHandler, so only an explicit broken-pipe signal maps to it;
   * anything unrecognized defaults to EIO, which is always reported.
   */
  public static int errnoFor(Throwable failure) {
    if (failure instanceof NoSuchFileException) {
      return ENOENT;
    }
    if (failure instanceof AccessDeniedException) {
      return EACCES;
    }
    if (failure instanceof FileAlreadyExistsException) {
      return EEXIST;
    }
    if (failure instanceof NotDirectoryException) {
      return ENOTDIR;
    }
    // A channel closed under a live handle (null message) is EBADF, never
    // EIO: it answers the same use-after-close question as a removed table
    // entry. Covers AsynchronousCloseException/ClosedByInterruptException.
    if (failure instanceof java.nio.channels.ClosedChannelException) {
      return EBADF;
    }
    if (failure instanceof java.nio.file.FileSystemException e) {
      String reason = e.getReason();
      if (reason != null) {
        if (reason.contains("Is a directory")) {
          return EISDIR;
        }
        if (reason.contains("No space left")) {
          return ENOSPC;
        }
        if (reason.contains("Broken pipe")) {
          return EPIPE;
        }
        if (reason.contains("Illegal seek")) {
          return ESPIPE;
        }
      }
    }
    if (failure instanceof java.io.FileNotFoundException) {
      return ENOENT;
    }
    if (failure instanceof IOException e) {
      String m = e.getMessage();
      if (m != null) {
        if (m.equals("Broken pipe") || m.contains("Broken pipe")) {
          return EPIPE;
        }
        if (m.equals("No space left on device") || m.contains("No space left")) {
          return ENOSPC;
        }
        if (m.equals("Stream Closed")
            || m.equals("Closed")
            || m.equals("Bad file descriptor")
            || m.equals("Channel closed")) {
          return EBADF;
        }
        if (m.equals("Is a directory") || m.contains("Is a directory")) {
          return EISDIR;
        }
        if (m.equals("No such file or directory")) {
          return ENOENT;
        }
        if (m.equals("Illegal seek") || m.contains("Illegal seek")) {
          return ESPIPE;
        }
        if (m.equals("Permission denied")) {
          return EACCES;
        }
        if (m.equals("Invalid argument")) {
          return EINVAL;
        }
        if (m.equals("Not a directory")) {
          return ENOTDIR;
        }
        if (m.equals("File exists")) {
          return EEXIST;
        }
      }
      return EIO;
    }
    if (failure instanceof SecurityException) {
      return EACCES;
    }
    // A channel that refuses the direction (NonReadable/NonWritableChannel)
    // reports the handle-state violation, like the mode pre-checks below.
    if (failure instanceof IllegalStateException) {
      return EBADF;
    }
    if (failure instanceof IllegalArgumentException) {
      return EINVAL;
    }
    return EIO;
  }

  /**
   * C-locale strerror text for a {@link #errnoFor} code, rendered into the
   * {@link IoError} message so the top handler shows both the POSIX name
   * and the numeric code (GHC native shape: {@code does not exist (No such
   * file or directory)}). Unknown codes stay explicit, never blank.
   */
  public static String strerror(int errno) {
    if (errno == ENOENT) {
      return "No such file or directory";
    }
    if (errno == EACCES) {
      return "Permission denied";
    }
    if (errno == EBADF) {
      return "Bad file descriptor";
    }
    if (errno == EEXIST) {
      return "File exists";
    }
    if (errno == EINVAL) {
      return "Invalid argument";
    }
    if (errno == EISDIR) {
      return "Is a directory";
    }
    if (errno == ENOTDIR) {
      return "Not a directory";
    }
    if (errno == EIO) {
      return "Input/output error";
    }
    if (errno == ENOSPC) {
      return "No space left on device";
    }
    if (errno == EPIPE) {
      return "Broken pipe";
    }
    if (errno == ESPIPE) {
      return "Illegal seek";
    }
    if (errno == EBUSY) {
      return "resource busy";
    }
    if (errno == EILSEQ) {
      return "Illegal byte sequence";
    }
    return "Unknown error";
  }

  /** Live table entry or a structured EBADF (never null, never NPE). */
  private static Entry liveEntry(Handle handle, String operation) throws IoError {
    if (handle == null) {
      throw new IoError(operation, "", EINVAL, "null handle", null);
    }
    Entry entry = HANDLES.get(handle.id);
    if (entry == null || entry.closed) {
      throw new IoError(operation, handle.path, EBADF, "handle is closed", null);
    }
    return entry;
  }

  private static String checkedPath(String path, String operation) throws IoError {
    if (path == null || path.isEmpty()) {
      throw new IoError(operation, path == null ? "" : path, EINVAL, "empty path", null);
    }
    if (path.indexOf('\0') >= 0) {
      throw new IoError(operation, path, EINVAL, "path contains NUL", null);
    }
    return path;
  }

  private static OpenOption[] openOptions(Mode mode) throws IoError {
    List<OpenOption> options = new ArrayList<>(4);
    switch (mode) {
      case READ -> options.add(StandardOpenOption.READ);
      case WRITE -> {
        options.add(StandardOpenOption.WRITE);
        options.add(StandardOpenOption.CREATE);
        options.add(StandardOpenOption.TRUNCATE_EXISTING);
      }
      case APPEND -> {
        options.add(StandardOpenOption.WRITE);
        options.add(StandardOpenOption.CREATE);
        options.add(StandardOpenOption.APPEND);
      }
      case READ_WRITE -> {
        options.add(StandardOpenOption.READ);
        options.add(StandardOpenOption.WRITE);
        options.add(StandardOpenOption.CREATE);
      }
      default -> throw new IoError("openFile", "", EINVAL, "unknown IOMode", null);
    }
    return options.toArray(new OpenOption[0]);
  }

  /** Test-only: drop every open entry (channels are closed best-effort). */
  public static void resetForTests() {
    synchronized (LOCK_MUTEX) {
      FILE_LOCKS.clear();
    }
    for (Integer id : List.copyOf(HANDLES.keySet())) {
      Entry entry = HANDLES.remove(id);
      if (entry != null) {
        entry.closed = true;
        try {
          entry.channel.close();
        } catch (IOException | RuntimeException ignored) {
          // Best-effort test reset: never throws.
        }
      }
    }
  }

  /** Test-only: number of currently open handles. */
  public static int openHandleCountForTests() {
    return HANDLES.size();
  }
}
