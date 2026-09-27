// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.FileDescriptor;
import java.io.FileOutputStream;
import java.io.IOException;

/**
 * ADR 0015 allowlist version 2: the one {@code capi unsafe} {@code write}.
 *
 * <p>Copies {@code count} bytes from a STATIC {@link Addr} to
 * {@link FileDescriptor#out} when the file descriptor is 1. Returns that count
 * as {@code Int#}. Success records errno 0. A non-static address, a descriptor
 * other than 1, or a count past the payload is a loud fault. This is not a
 * character encoding and it does not print through the launcher's decimal path.
 */
public final class FdWrite {
  private FdWrite() {}

  /**
   * errno for this row. 0 after a successful write. {@code __hscore_get_errno}
   * is not this binding.
   */
  private static int errno;

  /** errno of this row. 0 after a successful write. */
  public static int errno() {
    return errno;
  }

  /** One stream on fd 1. Never closed: closing it would close the descriptor. */
  private static final FileOutputStream OUT = new FileOutputStream(FileDescriptor.out);

  /**
   * @param fd file descriptor; only 1 is this row
   * @param addr a STATIC {@link Addr}
   * @param count unsigned number of bytes
   * @return the number of bytes written
   */
  public static long write(long fd, Object addr, long count) {
    if (fd != 1L) {
      throw fault("write fd " + fd + " is not 1");
    }
    if (!(addr instanceof Addr a) || a.profile != Addr.Profile.STATIC) {
      throw fault("write address is not a STATIC Addr");
    }
    byte[] payload = a.staticPayload();
    if (Long.compareUnsigned(count, payload.length) > 0) {
      throw fault("write count " + Long.toUnsignedString(count) + " past payload of " + payload.length);
    }
    int n = (int) count;
    try {
      synchronized (OUT) {
        OUT.write(payload, 0, n);
        errno = 0;
      }
    } catch (IOException ex) {
      throw fault("write to FileDescriptor.out failed");
    }
    return count;
  }

  private static IllegalStateException fault(String why) {
    return new IllegalStateException("REFUSED: " + why);
  }
}
