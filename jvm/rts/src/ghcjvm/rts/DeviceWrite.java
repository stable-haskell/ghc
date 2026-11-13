// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.FileDescriptor;
import java.io.FileOutputStream;
import java.io.IOException;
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
    if (fd != 1L && fd != 2L) {
      DeviceErrno.set(DeviceErrno.EBADF);
      return -1L;
    }
    byte[] bytes = payload(addr, count);
    if (bytes.length == 0) {
      // A zero write accepts nothing and fails nowhere: C returns 0 with
      // errno preserved. No syscall is needed (and none is made).
      return 0L;
    }
    FileChannel dst = fd == 1L ? OUT : ERR;
    Object lock = fd == 1L ? OUT_LOCK : ERR_LOCK;
    // One FileChannel.write is one write(2), so the accepted count is
    // exact and a short write of at most PIPE_BUF bytes stays atomic.
    // The monitor still serializes whole calls, so a thread arriving
    // while another fills an undrained pipe blocks on entry (DV3F3-1)
    // and writes once the pipe drains. There is no flag dance: the flag
    // is only read, never cleared or restored.
    synchronized (lock) {
      // Every write runs on the fd lane's worker thread, never on the
      // caller: a FileChannel.write on the calling thread would throw
      // ClosedByInterruptException and close fd 1/2 when the caller's
      // interrupt flag is (or becomes) set — even a pre-write flag check
      // leaves a race where an interrupt arriving mid-write still closes
      // the shared channel. The worker thread is never interrupted, so
      // the channel stays open however the caller's flag is set.
      DeviceWorker.Lane lane = fd == 1L ? DeviceWorker.Lane.OUT : DeviceWorker.Lane.ERR;
      DeviceWorker.WriteOutcome outcome = DeviceWorker.write(lane, dst, bytes);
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

  private static byte[] payload(Object addr, long count) {
    if (addr instanceof Addr a && a.profile() == Addr.Profile.STATIC) {
      byte[] p = a.staticPayload();
      if (Long.compareUnsigned(count, p.length) > 0) {
        throw fault("write count " + Long.toUnsignedString(count) + " past payload of " + p.length);
      }
      return Arrays.copyOf(p, (int) count);
    }
    if (addr instanceof Addr a && a.profile() == Addr.Profile.NATIVE) {
      if (!(a.owner instanceof NativeSegment seg) || seg.isClosed()) {
        throw fault("write native Addr owner closed or missing");
      }
      long offset = a.token;
      long size = seg.byteSize();
      if (offset < 0L
          || Long.compareUnsigned(offset, size) > 0
          || Long.compareUnsigned(count, size - offset) > 0) {
        throw fault("write count " + Long.toUnsignedString(count) + " past segment of " + size);
      }
      if (Long.compareUnsigned(count, Integer.MAX_VALUE) > 0) {
        throw fault("write count exceeds host array");
      }
      byte[] out = new byte[(int) count];
      for (int i = 0; i < out.length; i++) {
        out[i] = seg.getByte(offset + i);
      }
      return out;
    }
    throw fault("write address is not a STATIC or NATIVE Addr");
  }

  private static IllegalStateException fault(String why) {
    return new IllegalStateException("REFUSED: " + why);
  }
}
