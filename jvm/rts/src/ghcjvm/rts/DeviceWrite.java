// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.FileDescriptor;
import java.io.FileOutputStream;
import java.io.IOException;
import java.util.Arrays;

/**
 * ADR 0015 allowlist version 3: the ghc-internal {@code capi} {@code write}
 * rows (safe and unsafe share this implementation).
 *
 * <p>Copies {@code count} bytes to {@link FileDescriptor#out} when the file
 * descriptor is 1, or to {@link FileDescriptor#err} when it is 2. Never
 * {@code System.out}/{@code System.err}. Never {@code java.nio.charset}.
 * Returns the count as {@code Int#}: there are no short writes (the host
 * stream takes all bytes or throws). A descriptor other than 1 or 2 --
 * including fd 0, where a native write may succeed when the descriptor is
 * writable -- or any host {@link IOException} returns -1 with
 * {@link DeviceErrno#EBADF}. A successful call preserves the device errno,
 * matching C. An address that is neither STATIC nor NATIVE, or a count past
 * the payload/segment, is a loud fault. A write that would block the host
 * thread (full pipe) is a version-3 boundary: Hello writes less than pipe
 * capacity.
 */
public final class DeviceWrite {
  private DeviceWrite() {}

  /** One stream on fd 1. Never closed: closing it would close the descriptor. */
  private static final FileOutputStream OUT = new FileOutputStream(FileDescriptor.out);

  /** One stream on fd 2. Never closed: closing it would close the descriptor. */
  private static final FileOutputStream ERR = new FileOutputStream(FileDescriptor.err);

  /**
   * @param fd file descriptor; 1 writes stdout, 2 writes stderr
   * @param addr a STATIC {@link Addr} (literal bytes) or a NATIVE {@link Addr}
   *     (live {@link NativeSegment} owner, {@code offset + count} inside it)
   * @param count unsigned number of bytes
   * @return the count, or -1 with EBADF on a bad fd or host failure
   */
  public static long write(long fd, Object addr, long count) {
    if (fd != 1L && fd != 2L) {
      DeviceErrno.set(DeviceErrno.EBADF);
      return -1L;
    }
    byte[] bytes = payload(addr, count);
    FileOutputStream dst = fd == 1L ? OUT : ERR;
    try {
      synchronized (dst) {
        dst.write(bytes, 0, bytes.length);
      }
    } catch (IOException ex) {
      DeviceErrno.set(DeviceErrno.EBADF);
      return -1L;
    }
    return count;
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
