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
 * The write goes through a {@link FileChannel}, which makes one
 * {@code write(2)} and reports what the host accepted: the call returns the
 * accepted byte count -- all of {@code count}, or a short count when the
 * host took a prefix (a nonblocking pipe with room for some but not all
 * bytes), exactly like C. A short count preserves errno, matching C;
 * returning -1 there would make the Haskell retry layer re-send the
 * accepted prefix. Only when the host accepts nothing on a
 * nonblocking-full pipe does the call return -1, with EAGAIN, and the
 * Haskell layer ({@code throwErrnoIfMinus1RetryMayBlock}) waits and
 * retries. A descriptor other than 1 or 2 -- including fd 0, where a
 * native write may succeed when the descriptor is writable -- returns -1
 * with {@link DeviceErrno#EBADF}. A host {@link IOException} returns -1
 * with the platform errno for the failure ({@link #errnoFor}: broken pipe
 * is EPIPE, which GHC's silent-exit rule for stdout requires; anything
 * unrecognized is EIO, never EPIPE), never a blanket EBADF. A successful
 * call preserves the device errno, matching C. An address that is neither
 * STATIC nor NATIVE, or a count past the payload/segment, is a loud
 * fault. A write that would block the host thread (full blocking pipe)
 * is a version-3 boundary: Hello writes less than pipe capacity.
 *
 * <p>A set interrupt flag does not fail the write: it is cleared inside
 * the channel monitor around the single {@code write(2)} and restored
 * afterwards, so neither the RTS's own fdReady EINTR path (which
 * re-asserts the flag) nor an interrupt arriving while waiting for the
 * monitor (DV3F3-1) can poison the write, and the interruption itself
 * is not swallowed. An interrupt that lands DURING the syscall still
 * closes the channel and loses the fd for the whole process; that
 * residual window is a target-defined boundary (see the allowlist row).
 */
public final class DeviceWrite {
  private DeviceWrite() {}

  /** One channel on fd 1. Never closed: closing it would close the descriptor. */
  private static final FileChannel OUT = new FileOutputStream(FileDescriptor.out).getChannel();

  /** One channel on fd 2. Never closed: closing it would close the descriptor. */
  private static final FileChannel ERR = new FileOutputStream(FileDescriptor.err).getChannel();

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
    int written;
    // A set interrupt flag would make this interruptible-channel write
    // throw ClosedByInterruptException and CLOSE the channel, destroying
    // the fd for the whole process (DV3F2-1). The flag is cleared INSIDE
    // the monitor, right before the single write(2), and restored
    // afterwards (DV3F3-1): an interrupt arriving while BLOCKED on the
    // monitor would otherwise land after a pre-entry clear and poison
    // the write. The bytes still land, the short count still reports,
    // and the interruption is not swallowed. Only an interrupt landing
    // DURING the syscall still kills the channel (target-defined
    // boundary, see the class note).
    synchronized (dst) {
      boolean wasInterrupted = Thread.interrupted();
      try {
        written = dst.write(ByteBuffer.wrap(bytes));
      } catch (IOException ex) {
        DeviceErrno.set(errnoFor(ex));
        return -1L;
      } finally {
        if (wasInterrupted) {
          Thread.currentThread().interrupt();
        }
      }
    }
    if (written == 0) {
      // The host accepted nothing on a nonblocking-full pipe: C write(2)
      // reports -1/EAGAIN here, and the Haskell layer waits and retries.
      DeviceErrno.set(DeviceErrno.EAGAIN);
      return -1L;
    }
    // Bytes accepted, all or short: C returns the count, errno preserved.
    return written;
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
    if (addr instanceof Addr a && a.profile == Addr.Profile.STATIC) {
      byte[] p = a.staticPayload();
      if (Long.compareUnsigned(count, p.length) > 0) {
        throw fault("write count " + Long.toUnsignedString(count) + " past payload of " + p.length);
      }
      return Arrays.copyOf(p, (int) count);
    }
    if (addr instanceof Addr a && a.profile == Addr.Profile.NATIVE) {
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
