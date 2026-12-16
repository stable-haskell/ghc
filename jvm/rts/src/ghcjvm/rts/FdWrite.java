// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.FileDescriptor;
import java.io.FileOutputStream;
import java.io.IOException;
import java.nio.ByteBuffer;
import java.nio.channels.FileChannel;

/**
 * ADR 0015 allowlist version 2: the one {@code capi unsafe} {@code write}.
 *
 * <p>Copies {@code count} bytes from a STATIC {@link Addr} to
 * {@link FileDescriptor#out} when the file descriptor is 1. Returns that count
 * as {@code Int#}. Success records errno 0. A non-static address, a descriptor
 * other than 1, or a count past the terminator is a loud fault. This is not a
 * character encoding and it does not print through the launcher's decimal path.
 *
 * <p>The address's token offset is honoured (H2a fix H2-1): the bytes copied
 * are the suffix visible at the address, as native {@code write(2)} from
 * {@code plusAddr# lit n#} writes the suffix. H2F-1: the count may include
 * the NUL terminator (count == suffix length + 1 emits {@code 0x00} as the
 * last byte, as native {@code write(1, p+3, 3)} yields {@code 6c 6f 00});
 * one past the terminator, or a token outside {@code [0, len]}, refuses.
 *
 * <p>Host failure (wave 303): the channel write loops on the accepted
 * prefix exactly like C {@code write(2)} retries. A failure after a
 * partial acceptance (reader closed mid-write on a large pipe, the T4889
 * shape) returns the accepted prefix with the mapped errno recorded
 * ({@link DeviceWrite#errnoFor}: broken pipe is {@code EPIPE}, which
 * GHC's silent-exit rule needs); a failure accepting nothing returns
 * {@code -1} with that errno. Validation refusals above stay loud faults.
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

  /** The fd-1 channel (same descriptor as {@link #OUT}); counted writes. */
  private static final FileChannel OUT_CH = OUT.getChannel();

  /**
   * @param fd file descriptor; only 1 is this row
   * @param addr a STATIC {@link Addr}
   * @param count unsigned number of bytes
   * @return the number of bytes written
   */
  public static long write(long fd, Object addr, long count) {
    MallocOps.flushCStdioIfNeeded();
    // B3 I/O hot-path cold outlining: refusal construction rides cold
    // helpers so this entry carries zero string concatenation.
    // B3 Posix-IO (See Note [B3 Posix IO Inline Budget] in {@link PosixFdOps}).
    if (fd != 1L) {
      throw refuseWriteFd(fd);
    }
    // W19-2: this direct fd-1 sink keeps its own bytes unbuffered, but
    // drains coalesced stdout bytes first so kernel order is preserved.
    DeviceWrite.flushStdout();
    if (!(addr instanceof Addr a) || a.profile() != Addr.Profile.STATIC) {
      throw fault(NOT_STATIC);
    }
    // The suffix visible at the address's token offset; an out-of-range
    // token refuses here, before any byte is written. H2F-1: the count
    // may include the NUL terminator (suffix length + 1 emits 0x00);
    // one past the terminator refuses. staticPayload stays the exact
    // suffix (H0/H1 pin); the terminator is appended here only.
    byte[] suffix = a.staticPayload();
    long limit = (long) suffix.length + 1L;
    if (Long.compareUnsigned(count, limit) > 0) {
      throw refuseWriteCount(count, suffix.length);
    }
    int n = (int) count;
    // Counted channel writes: a partial acceptance followed by a host
    // failure (broken pipe on a large write) returns the accepted prefix
    // instead of losing the count in a loud fault, so the Haskell retry
    // layer resends only the remainder (see the class note).
    ByteBuffer view;
    if (n == suffix.length + 1) {
      byte[] withTerminator = new byte[n];
      System.arraycopy(suffix, 0, withTerminator, 0, suffix.length);
      view = ByteBuffer.wrap(withTerminator);
    } else {
      view = ByteBuffer.wrap(suffix, 0, n);
    }
    synchronized (OUT) {
      int accepted = 0;
      try {
        while (view.hasRemaining()) {
          int w = OUT_CH.write(view);
          if (w < 0) {
            break;
          }
          accepted += w;
          if (w == 0) {
            break;
          }
        }
      } catch (IOException ex) {
        int mapped = DeviceWrite.errnoFor(ex);
        DeviceErrno.set(mapped);
        errno = mapped;
        return accepted > 0 ? (long) accepted : -1L;
      }
      if (accepted == 0 && n > 0) {
        DeviceErrno.set(DeviceErrno.EAGAIN);
        errno = DeviceErrno.EAGAIN;
        return -1L;
      }
      errno = 0;
      return accepted;
    }
  }

  private static IllegalStateException fault(String why) {
    return new IllegalStateException("REFUSED: " + why);
  }

  /** B3 I/O hot-path cold outlining: prebuilt constant refusal, no concatenation. */
  private static final String NOT_STATIC = "write address is not a STATIC Addr";

  /** B3 I/O hot-path cold outlining: cold bad-fd refusal constructor. */
  private static IllegalStateException refuseWriteFd(long fd) {
    return fault("write fd " + fd + " is not 1");
  }

  /** B3 I/O hot-path cold outlining: cold overrun-refusal constructor. */
  private static IllegalStateException refuseWriteCount(long count, int len) {
    return fault(
        "write count " + Long.toUnsignedString(count) + " past payload of " + len);
  }
}
