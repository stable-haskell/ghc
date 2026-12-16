// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.FileDescriptor;
import java.io.FileOutputStream;
import java.io.IOException;
import java.nio.ByteBuffer;
import java.nio.channels.FileChannel;
import java.util.Arrays;

/**
 * ADR 0015 allowlist version 3: the ghc-internal {@code capi} {@code write}
 * rows (safe and unsafe share this implementation).
 *
 * <p>Copies {@code count} bytes to {@link FileDescriptor#out} when the file
 * descriptor is 1, or to {@link FileDescriptor#err} when it is 2. Never
 * {@code System.out}/{@code System.err}. Never {@code java.nio.charset}.
 * The write goes through a {@link FileChannel}, one
 * {@code FileChannel.write} per call on the fd's lane worker thread,
 * never interrupted ({@link DeviceWorker}): one host {@code write(2)} that
 * reports what the host accepted, so the call returns the accepted byte
 * count -- all of {@code count}, or a short count when the host took a
 * prefix (a nonblocking pipe with room for some but not all bytes),
 * exactly like C, and a write of at most PIPE_BUF bytes with too little
 * room fails atomically with -1/EAGAIN and nothing written (DV5-1). A
 * short count preserves errno, matching C; returning -1 there would make
 * the Haskell retry layer re-send the accepted prefix. Only when the host
 * accepts nothing on a nonblocking-full pipe does the call return -1, with
 * EAGAIN, and the Haskell layer ({@code throwErrnoIfMinus1RetryMayBlock})
 * waits and retries. A descriptor other than 1 or 2 -- including fd 0,
 * where a native write may succeed when the descriptor is writable --
 * returns -1 with {@link DeviceErrno#EBADF}. A host {@link IOException}
 * returns -1 with the platform errno for the failure ({@link #errnoFor}:
 * broken pipe is EPIPE, which GHC's silent-exit rule for stdout requires;
 * anything unrecognized is EIO, never EPIPE), never a blanket EBADF. A
 * successful call preserves the device errno, matching C. An address that
 * is neither STATIC nor NATIVE, or a count past the payload/segment, is a
 * loud fault. A write that would block the host thread (full blocking
 * pipe) is a version-3 boundary: Hello writes less than pipe capacity.
 *
 * <p>The channel write always runs on the fd's lane worker, never on
 * the caller, so a set
 * interrupt flag on the calling thread neither fails the write nor closes
 * the channel: the call touches no interrupt API, needs no
 * clear-and-restore dance around the monitor (DV3F2-1, DV3F3-1), and lets
 * the flag pass through untouched. No window of this call can lose the fd
 * (an in-place channel write would throw ClosedByInterruptException and
 * close the channel, with it the fd for the whole process, when the flag
 * is set before or during the write — a pre-write flag check alone leaves
 * that race open).
 *
 * <p>Write throughput (DV5-2, Darwin temurin 25.0.3, 1 MiB in 8 KiB
 * calls): about 13 ms to a drained pipe and to /dev/null, against about
 * 1100 ms pipe / 810 ms null for the byte-wise write this replaced and
 * about 5 ms for the pre-regression direct channel write. No gate pins
 * this; the quote is the measurement.
 *
 * <p>W19-2 fd-1 coalescing: see the buffer note below. The per-call
 * single-write contract above still holds for fd 2 and for every bypass
 * (terminal, opt-out, buffer-empty large writes); small fd-1 writes to
 * pipes/files coalesce and drain under the documented flush rules.
 */
public final class DeviceWrite {
  private DeviceWrite() {}

  /** One channel on fd 1. Never closed: closing it would close the descriptor. */
  private static final FileChannel OUT = new FileOutputStream(FileDescriptor.out).getChannel();

  /** One channel on fd 2. Never closed: closing it would close the descriptor. */
  private static final FileChannel ERR = new FileOutputStream(FileDescriptor.err).getChannel();

  /** Serializes whole fd-1 calls; a waiter behind a blocking pipe shows BLOCKED. */
  private static final Object OUT_LOCK = new Object();

  /** Serializes whole fd-2 calls; a waiter behind a blocking pipe shows BLOCKED. */
  private static final Object ERR_LOCK = new Object();

  /**
   * @param fd file descriptor; 1 writes stdout, 2 writes stderr
   * @param addr a STATIC {@link Addr} (literal bytes) or a NATIVE {@link Addr}
   *     (live {@link NativeSegment} owner, {@code offset + count} inside it)
   * @param count unsigned number of bytes
   * @return the accepted byte count (all or short), 0 on an empty write,
   *     or -1 with EBADF on a bad fd, -1 with EAGAIN when a nonblocking
   *     host accepted nothing, or -1 with the platform errno
   *     ({@link #errnoFor}) on a host failure
   */
  public static long write(long fd, Object addr, long count) {
    MallocOps.flushCStdioIfNeeded();
    // B3 Posix-IO (See Note [B3 Posix IO Inline Budget] in {@link PosixFdOps}):
    // fd dispatch first (EBADF before any payload contact), cold payload
    // refusals out of line, slice rides the lane worker with no copy.
    if (fd != 1L && fd != 2L) {
      DeviceErrno.set(DeviceErrno.EBADF);
      return -1L;
    }
    if (fd == 1L) {
      // W19-2: stdout coalescing (see the buffer note on OUT_LOCK).
      // B3 Device-IO: the STATIC payload leg returns the suffix (see
      // payload), so the accepted length is the count, not the array
      // length; the cast is exact (see payload).
      byte[] bytes = payload(addr, count);
      if (count == 0L) {
        // A zero write accepts nothing and fails nowhere: C returns 0 with
        // errno preserved. No syscall is needed (and none is made).
        return 0L;
      }
      return writeStdout(bytes, 0, (int) count);
    }
    // W19-2: stderr ordering — drain buffered stdout bytes first so they
    // precede any stderr byte on the kernel timeline (the flush takes only
    // OUT_LOCK, never while holding ERR_LOCK, so no lock cycle exists).
    flushStdout();
    // B3 Device-IO: the STATIC payload leg returns the suffix (see
    // payload); the slice overload below writes exactly the accepted
    // count with no exact-size copy temporary. The cast is exact (see
    // payload).
    byte[] bytes = payload(addr, count);
    if (count == 0L) {
      // A zero write accepts nothing and fails nowhere: C returns 0 with
      // errno preserved. No syscall is needed (and none is made).
      return 0L;
    }
    // One FileChannel.write is one write(2), so the accepted count is
    // exact and a short write of at most PIPE_BUF bytes stays atomic.
    // The monitor still serializes whole calls, so a thread arriving
    // while another fills an undrained pipe blocks on entry (DV3F3-1)
    // and writes once the pipe drains. There is no flag dance: the flag
    // is only read, never cleared or restored.
    synchronized (ERR_LOCK) {
      // Every write runs on the fd lane's worker thread, never on the
      // caller: a FileChannel.write on the calling thread would throw
      // ClosedByInterruptException and close fd 1/2 when the caller's
      // interrupt flag is (or becomes) set — even a pre-write flag check
      // leaves a race where an interrupt arriving mid-write still closes
      // the shared channel. The worker thread is never interrupted, so
      // the channel stays open however the caller's flag is set.
      // B3 Device-IO: the slice rides the worker task directly (no
      // copy temporary); the lane await covers the worker's read, and
      // the slice stays unmutated until the call returns.
      DeviceWorker.WriteOutcome outcome =
          DeviceWorker.write(DeviceWorker.Lane.ERR, ERR, bytes, 0, (int) count);
      if (outcome.failure() != null) {
        // The host accepted nothing reportable: C reports -1 here (EAGAIN
        // on a nonblocking-full pipe, EPIPE on a broken pipe), and the
        // Haskell layer waits and retries where it must.
        DeviceErrno.set(errnoFor(outcome.failure()));
        return -1L;
      }
      int written = outcome.written();
      if (written == 0) {
        // The host accepted nothing on a nonblocking-full pipe: C write(2)
        // reports -1/EAGAIN here, and the Haskell layer waits and retries.
        DeviceErrno.set(DeviceErrno.EAGAIN);
        return -1L;
      }
      // Bytes accepted, all or short: C returns the count, errno preserved.
      return written;
    }
  }

  // ------------------------------------------------- W19-2 stdout buffering
  //
  // Small Haskell Handle writes to fd 1 (line-buffered NoFib text loops)
  // used to cost one FFM/host write(2) per chunk. When fd 1 is not a
  // terminal (a pipe or regular file, as in benchmarks and captures),
  // up to 64 KiB coalesce in a plain Java buffer drained by the same lane
  // worker with the same errno mapping (buffering is committed on: W19-2
  // graduate, no kill switch). Flush rules (all cheap no-ops
  // when the buffer is empty):
  // <ul>
  //   <li>before every fd-2 write (interleaved stdout/stderr ordering);</li>
  //   <li>before every fd-0 read (prompts precede blocking input);</li>
  //   <li>on {@code close}/{@code dup2} touching fd 1 and on {@code
  //   isatty} for fd 0-2;</li>
  //   <li>at RTS exit (runIo teardown, hsExit, JarMain) and at JVM exit
  //   via a lazily-armed shutdown hook (covers forked probes that never
  //   enter Main).</li>
  // </ul>
  // A terminal fd 1 bypasses entirely: byte and
  // syscall behavior is then exactly today's. Large writes (at least the
  // buffer size with an empty buffer) also bypass with one native write
  // and exact short/EAGAIN semantics, preserving the blocked-pipe
  // backpressure the DV6 probes assert.

  /** Coalescing capacity for fd 1 when buffering engages. */
  static final int STDOUT_BUF_CAP = 65536;

  /** Coalesced fd-1 bytes, allocated lazily on first buffered write. */
  private static byte[] stdoutBuf;

  /** Live prefix length of {@link #stdoutBuf}. Guarded by {@link #OUT_LOCK}. */
  private static int stdoutLen;

  /**
   * Cached buffering decision (null until the first fd-1 write): buffer
   * unless fd 1 is a terminal. The {@code isatty} probe sets the device
   * errno, so the decision saves and restores it; later writes reuse the
   * bit with no probe and no errno contact.
   */
  private static volatile Boolean stdoutBuffered;

  /** True once the JVM-exit drain hook is armed (lazily, with the buffer). */
  private static volatile boolean stdoutHookArmed;

  /**
   * Native fd-1 channel writes issued (every {@code write(2)}, full or
   * short). Guarded by {@link #OUT_LOCK}. The coalescing gate compares
   * this across phases: buffered small writes issue hundreds, unbuffered
   * issue one per call, independent of machine speed.
   */
  private static long directWriteCount;

  /** Whether fd-1 writes coalesce (decided once, errno-preserving). */
  private static boolean bufferingStdout() {
    Boolean b = stdoutBuffered;
    if (b != null) {
      return b.booleanValue();
    }
    synchronized (OUT_LOCK) {
      b = stdoutBuffered;
      if (b == null) {
        int savedErrno = DeviceErrno.get();
        boolean on;
        try {
          on = DeviceTty.isatty(1L) == 0L;
        } finally {
          DeviceErrno.set(savedErrno);
        }
        stdoutBuffered = Boolean.valueOf(on);
        b = Boolean.valueOf(on);
      }
      return b.booleanValue();
    }
  }

  /**
   * One native fd-1 write with the exact legacy contract (single channel
   * write, short/EAGAIN mapping). Used for the bypass paths and for flush
   * chunks. The caller holds {@link #OUT_LOCK}.
   */
  private static long directWrite1(byte[] src, int off, int len) {
    // B3 I/O hot-path: the slice rides the worker task directly (no
    // copyOfRange temporary); the lane await covers the worker's read.
    directWriteCount++;
    DeviceWorker.WriteOutcome outcome =
        DeviceWorker.write(DeviceWorker.Lane.OUT, OUT, src, off, len);
    if (outcome.failure() != null) {
      DeviceErrno.set(errnoFor(outcome.failure()));
      return -1L;
    }
    int written = outcome.written();
    if (written == 0) {
      DeviceErrno.set(DeviceErrno.EAGAIN);
      return -1L;
    }
    return written;
  }

  /**
   * Drain the buffer with direct channel writes (caller holds {@link
   * #OUT_LOCK}). True when empty afterwards; on host failure or EAGAIN the
   * undrained remainder stays buffered, errno is set, and false returns
   * (the triggering write reports {@code -1}, matching a host write that
   * accepted nothing).
   */
  private static boolean flushLocked() {
    while (stdoutLen > 0) {
      // B3 I/O hot-path: the buffered prefix rides the worker task
      // directly (no copyOfRange temporary). Safe: the caller holds
      // OUT_LOCK and the lane await covers the worker's read before
      // any shift or reuse below.
      int chunkLen = stdoutLen;
      directWriteCount++;
      DeviceWorker.WriteOutcome outcome =
          DeviceWorker.write(DeviceWorker.Lane.OUT, OUT, stdoutBuf, 0, chunkLen);
      if (outcome.failure() != null) {
        DeviceErrno.set(errnoFor(outcome.failure()));
        return false;
      }
      int written = outcome.written();
      if (written <= 0) {
        DeviceErrno.set(DeviceErrno.EAGAIN);
        return false;
      }
      if (written >= stdoutLen) {
        stdoutLen = 0;
        return true;
      }
      int left = stdoutLen - written;
      System.arraycopy(stdoutBuf, written, stdoutBuf, 0, left);
      stdoutLen = left;
    }
    return true;
  }

  /** Ensure the buffer (and the JVM-exit drain hook) exist. */
  private static void ensureStdoutBuf() {
    if (stdoutBuf == null) {
      stdoutBuf = new byte[STDOUT_BUF_CAP];
      armShutdownFlush();
    }
  }

  /** Arm the once-per-process JVM-exit drain (best-effort, never throws). */
  private static void armShutdownFlush() {
    if (stdoutHookArmed) {
      return;
    }
    stdoutHookArmed = true;
    try {
      Runtime.getRuntime()
          .addShutdownHook(new Thread(DeviceWrite::shutdownFlush, "ghcjvm-stdout-flush"));
    } catch (IllegalStateException | SecurityException e) {
      stdoutHookArmed = false;
    }
  }

  /**
   * JVM-exit drain: direct channel writes (the lane workers are daemon and
   * may be gone), never throws, never blocks the hook with a stale errno.
   * EPIPE and any failure are swallowed: the descriptor is dying with the
   * process and there is no Haskell layer left to report to.
   */
  private static void shutdownFlush() {
    try {
      byte[] chunk;
      synchronized (OUT_LOCK) {
        if (stdoutBuf == null || stdoutLen == 0) {
          return;
        }
        chunk = Arrays.copyOfRange(stdoutBuf, 0, stdoutLen);
        stdoutLen = 0;
      }
      ByteBuffer bb = ByteBuffer.wrap(chunk);
      while (bb.hasRemaining()) {
        try {
          if (OUT.write(bb) <= 0) {
            break;
          }
        } catch (IOException e) {
          break;
        }
      }
    } catch (Throwable t) {
      // Never fail JVM shutdown for buffered stdout.
    }
  }

  /**
   * Append {@code len} bytes at {@code src[off]} to the stdout buffer,
   * flushing as needed. Returns {@code len} with errno preserved on full
   * acceptance. When a mid-write flush fails after part of {@code src}
   * was already copied into the buffer, returns the accepted prefix
   * ({@code len - remaining}, errno from the flush): those bytes are
   * buffered and committed, so the Haskell retry layer must resend only
   * the remainder — reporting {@code -1} there would resend the whole
   * chunk and duplicate the buffered prefix on a large pipe (the T4889
   * shape). {@code -1} is returned only when nothing was accepted.
   */
  private static long bufferStdoutLocked(byte[] src, int off, int len) {
    int at = off;
    int remaining = len;
    while (remaining > 0) {
      int room = STDOUT_BUF_CAP - stdoutLen;
      if (room == 0) {
        if (!flushLocked()) {
          int acceptedPrefix = len - remaining;
          return acceptedPrefix > 0 ? (long) acceptedPrefix : -1L;
        }
        room = STDOUT_BUF_CAP - stdoutLen;
        if (room == 0) {
          DeviceErrno.set(DeviceErrno.EAGAIN);
          int acceptedPrefix = len - remaining;
          return acceptedPrefix > 0 ? (long) acceptedPrefix : -1L;
        }
      }
      int take = Math.min(room, remaining);
      System.arraycopy(src, at, stdoutBuf, stdoutLen, take);
      stdoutLen += take;
      at += take;
      remaining -= take;
    }
    return (long) len;
  }

  /**
   * fd-1 sink shared by {@link #write} and the raw-fd path: buffers small
   * writes when coalescing engages, otherwise (terminal, opt-out, or a
   * buffer-empty write of at least the buffer size) performs one native
   * write with exact short/EAGAIN semantics. Zero lengths return 0 with
   * no probe, no syscall, and no errno contact.
   */
  static long writeStdout(byte[] src, int off, int len) {
    if (len == 0) {
      return 0L;
    }
    synchronized (OUT_LOCK) {
      if (!bufferingStdout() || DeviceWorker.isOutLaneDead()) {
        // Dead lane: bypass coalescing so the write fails promptly with
        // the named error instead of buffering an undrainable byte (DV6-4).
        return directWrite1(src, off, len);
      }
      ensureStdoutBuf();
      if (stdoutLen == 0 && len >= STDOUT_BUF_CAP) {
        return directWrite1(src, off, len);
      }
      // Accepted prefix on a mid-write flush failure (see
      // bufferStdoutLocked): -1 only when nothing was accepted.
      long accepted = bufferStdoutLocked(src, off, len);
      return accepted < 0L ? -1L : accepted;
    }
  }

  /**
   * fd-1 sink for the native-segment raw-fd path ({@code PosixFdOps.write}
   * copies the validated in-span slice in buffer-sized pieces through
   * {@link #writeStdout}, so buffering, bypass, and short-count rules all
   * match the descriptor path). A flush/direct failure reports the
   * accepted prefix (or {@code -1} with errno when nothing was accepted),
   * matching one native {@code write(2)}.
   */
  static long writeStdoutNative(java.lang.foreign.MemorySegment src, long count) {
    if (count == 0) {
      return 0L;
    }
    // B3 Device-IO: the buffered path copies the segment straight into
    // the buffer (no per-piece temporary, one copy instead of two); the
    // unbuffered path rides the direct helper below. Same flush, bypass,
    // short-count, and EAGAIN rules. The whole call holds OUT_LOCK (the
    // documented whole-call serialization); the old per-piece locking
    // took the same edges, only finer.
    synchronized (OUT_LOCK) {
      if (!bufferingStdout() || DeviceWorker.isOutLaneDead()) {
        // Dead lane: bypass coalescing so the write fails promptly with
        // the named error instead of buffering an undrainable byte (DV6-4).
        return writeStdoutNativeDirect(src, count);
      }
      ensureStdoutBuf();
      java.lang.foreign.MemorySegment dstView =
          java.lang.foreign.MemorySegment.ofArray(stdoutBuf);
      long at = 0;
      while (Long.compareUnsigned(at, count) < 0) {
        int room = STDOUT_BUF_CAP - stdoutLen;
        if (room == 0) {
          if (!flushLocked()) {
            return at > 0 ? at : -1L;
          }
          room = STDOUT_BUF_CAP - stdoutLen;
          if (room == 0) {
            DeviceErrno.set(DeviceErrno.EAGAIN);
            return at > 0 ? at : -1L;
          }
        }
        // take <= STDOUT_BUF_CAP, so the int cast is exact.
        int take = (int) Math.min((long) room, count - at);
        if (stdoutLen == 0 && take >= STDOUT_BUF_CAP) {
          // Buffer-empty full piece: one native write with exact
          // short/EAGAIN semantics (see writeStdout).
          byte[] one = new byte[take];
          java.lang.foreign.MemorySegment.copy(
              src, at, java.lang.foreign.MemorySegment.ofArray(one), 0, take);
          long w = directWrite1(one, 0, take);
          if (w < 0) {
            return at > 0 ? at : -1L;
          }
          if (w < (long) take) {
            // Short native write: the accepted prefix, for the Haskell
            // retry layer.
            return at + w;
          }
          at += w;
          continue;
        }
        java.lang.foreign.MemorySegment.copy(src, at, dstView, stdoutLen, take);
        stdoutLen += take;
        at += take;
      }
      return count;
    }
  }

  /**
   * B3 Device-IO hot-path: the unbuffered (terminal, opt-out, or dead
   * lane) native-segment fd-1 sink, out of line so the buffered entry
   * above stays small. Verbatim motion of the pre-fusion loop:
   * buffer-sized pieces with exact short/EAGAIN prefix rules. The caller
   * holds {@link #OUT_LOCK}.
   */
  private static long writeStdoutNativeDirect(
      java.lang.foreign.MemorySegment src, long count) {
    long at = 0;
    while (Long.compareUnsigned(at, count) < 0) {
      long pieceLong = Math.min((long) STDOUT_BUF_CAP, count - at);
      int piece = (int) pieceLong;
      byte[] one = new byte[piece];
      java.lang.foreign.MemorySegment.copy(src, at, java.lang.foreign.MemorySegment.ofArray(one), 0, piece);
      long w = directWrite1(one, 0, piece);
      if (w < 0) {
        return at > 0 ? at : -1L;
      }
      if (w < (long) piece) {
        // Short native write: the accepted prefix, for the Haskell retry
        // layer.
        return at + w;
      }
      at += w;
    }
    return count;
  }

  /**
   * Drain buffered stdout bytes (no-op when empty or never buffered).
   * Called before stderr writes, stdin reads, fd-1 close/dup2, qualifying
   * isatty probes, and at RTS/JVM exit. Errors stay in {@link DeviceErrno}
   * for the triggering write to report.
   */
  public static void flushStdout() {
    synchronized (OUT_LOCK) {
      if (stdoutBuf == null || stdoutLen == 0) {
        return;
      }
      flushLocked();
    }
  }

  /**
   * Test-only reset: drop buffered bytes and the cached decision without
   * a syscall. Call only when the buffer is known empty (or its loss is
   * the point of the test).
   */
  public static void resetStdoutForTests() {
    synchronized (OUT_LOCK) {
      stdoutBuf = null;
      stdoutLen = 0;
      stdoutBuffered = null;
      directWriteCount = 0;
    }
  }

  /**
   * Native fd-1 channel writes issued since the last
   * {@link #resetStdoutForTests}. Test-only probe for the coalescing
   * gate (buffered phases issue ~bytes/64K, direct phases one per call).
   */
  public static long directWriteCountForTests() {
    synchronized (OUT_LOCK) {
      return directWriteCount;
    }
  }

  /**
   * Test-only buffering override: force coalescing on ({@code true}) or
   * off ({@code false}) regardless of the terminal probe and the opt-out
   * property, allocating the buffer on enable. Lets gates verify the
   * coalescing path deterministically even when the harness stdout is a
   * terminal. Pair with {@link #resetStdoutForTests} to restore the
   * probed decision.
   */
  public static void setStdoutBufferForTests(boolean on) {
    synchronized (OUT_LOCK) {
      if (on) {
        ensureStdoutBuf();
      }
      stdoutBuffered = Boolean.valueOf(on);
    }
  }

  /**
   * Whether fd-1 writes currently coalesce (decision bit only; allocating
   * nothing). Test-only probe for the buffering gate.
   */
  public static boolean isBufferingStdoutForTests() {
    Boolean b = stdoutBuffered;
    return b != null && b.booleanValue();
  }

  /**
   * The platform errno for a host write failure, read off the JDK exception
   * message (the C-locale strerror text: the JVM never sets LC_MESSAGES, so
   * it is English on every host locale). "Broken pipe" is EPIPE: GHC's
   * TopHandler exits 0 silently on an EPIPE stdout error, so the mapping
   * must get this case right. "Resource temporarily unavailable" is EAGAIN:
   * the Haskell layer ({@code throwErrnoIfMinus1RetryMayBlock}) waits and
   * retries, so the shim returns -1 without blocking. "Input/output error"
   * is EIO: a pty hangup reports errno 5 natively, and mapping it to EPIPE
   * would wrongly trigger the silent-exit rule. EINVAL, ENXIO, EFBIG and
   * EDQUOT map likewise, with both C-locale strerror texts where Darwin
   * and Linux differ. A closed stream is EBADF, matching a native write to
   * a closed fd. Anything unrecognized defaults to EIO: EPIPE is the one
   * errno with a silent-exit side effect in GHC's TopHandler, so no
   * failure may default to it; EIO is always reported.
   */
  static int errnoFor(IOException ex) {
    String m = ex.getMessage();
    if ("Broken pipe".equals(m)) {
      return DeviceErrno.EPIPE;
    }
    if ("No space left on device".equals(m)) {
      return DeviceErrno.ENOSPC;
    }
    if ("Resource temporarily unavailable".equals(m)) {
      return DeviceErrno.EAGAIN;
    }
    if ("Input/output error".equals(m)) {
      return DeviceErrno.EIO;
    }
    if ("Invalid argument".equals(m)) {
      return DeviceErrno.EINVAL;
    }
    if ("No such device or address".equals(m) || "Device not configured".equals(m)) {
      return DeviceErrno.ENXIO;
    }
    if ("File too large".equals(m)) {
      return DeviceErrno.EFBIG;
    }
    if ("Disk quota exceeded".equals(m) || "Disc quota exceeded".equals(m)) {
      return DeviceErrno.EDQUOT;
    }
    if ("Stream Closed".equals(m) || "Bad file descriptor".equals(m)) {
      return DeviceErrno.EBADF;
    }
    return DeviceErrno.EIO;
  }

  /**
   * The validated bytes for one {@link #write}: the STATIC suffix (see
   * {@link Addr#staticPayload}: bytes {@code [token, len)}, freshly
   * copied and unshared) or an exact-count NATIVE copy. Callers use the
   * accepted prefix {@code [0, (int) count)}: the cast is exact because
   * the overrun guards below admit only {@code count <= length} (STATIC:
   * the suffix length is an {@code int}; NATIVE: the TOO_BIG guard), and
   * the shared suffix/slice stays unmutated until the worker await
   * returns (see the callers and {@link DeviceWorker#write}).
   *
   * <p>B3 Device-IO: the STATIC leg returns the suffix directly instead
   * of an exact-count second copy (one copy per write instead of two;
   * the buffered fd-1 sink copies the accepted prefix straight into the
   * buffer and the fd-2 leg rides the worker slice overload).
   */
  private static byte[] payload(Object addr, long count) {
    // B3 I/O hot-path cold outlining: refusal construction rides cold
    // helpers so this entry carries zero string concatenation. The NATIVE
    // leg copies with one bulk segment copy instead of a per-byte loop.
    if (addr instanceof Addr a && a.profile() == Addr.Profile.STATIC) {
      byte[] p = a.staticPayload();
      if (Long.compareUnsigned(count, p.length) > 0) {
        throw refuseStaticOverrun(count, p.length);
      }
      return p;
    }
    if (addr instanceof Addr a && a.profile() == Addr.Profile.NATIVE) {
      if (!(a.owner instanceof NativeSegment seg) || seg.isClosed()) {
        throw fault(CLOSED_OWNER);
      }
      long offset = a.token;
      long size = seg.byteSize();
      if (offset < 0L
          || Long.compareUnsigned(offset, size) > 0
          || Long.compareUnsigned(count, size - offset) > 0) {
        throw refuseSegmentOverrun(count, size);
      }
      if (Long.compareUnsigned(count, Integer.MAX_VALUE) > 0) {
        throw fault(TOO_BIG);
      }
      byte[] out = new byte[(int) count];
      if (out.length != 0) {
        java.lang.foreign.MemorySegment.copy(
            seg.segment(), offset, java.lang.foreign.MemorySegment.ofArray(out), 0, out.length);
      }
      return out;
    }
    throw fault(BAD_ADDR);
  }

  /** B3 I/O hot-path cold outlining: prebuilt constant refusals, no concatenation. */
  private static final String CLOSED_OWNER = "write native Addr owner closed or missing";

  /** B3 I/O hot-path cold outlining: prebuilt constant refusals, no concatenation. */
  private static final String TOO_BIG = "write count exceeds host array";

  /** B3 I/O hot-path cold outlining: prebuilt constant refusals, no concatenation. */
  private static final String BAD_ADDR = "write address is not a STATIC or NATIVE Addr";

  /** B3 I/O hot-path cold outlining: cold overrun-refusal constructor. */
  private static IllegalStateException refuseStaticOverrun(long count, int len) {
    return fault(
        "write count " + Long.toUnsignedString(count) + " past payload of " + len);
  }

  /** B3 I/O hot-path cold outlining: cold overrun-refusal constructor. */
  private static IllegalStateException refuseSegmentOverrun(long count, long size) {
    return fault("write count " + Long.toUnsignedString(count) + " past segment of " + size);
  }

  private static IllegalStateException fault(String why) {
    return new IllegalStateException("REFUSED: " + why);
  }
}
