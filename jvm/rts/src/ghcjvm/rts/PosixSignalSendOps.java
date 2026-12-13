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
 * Real libc {@code killpg} / {@code raise} legs for the pinned
 * {@code ccall unsafe} unix-2.8.8.0 rows (slot signal59):
 * {@code c_killpg :: CPid -> CInt -> IO CInt} and
 * {@code c_raise :: CInt -> IO CInt} (process-1.6.29.0
 * {@code System.Process.Posix} uses the same {@code killpg} label).
 * The sibling {@code c_kill :: CPid -> CInt -> IO CInt} rides the
 * existing {@link PosixPidOps#kill(long, long)} leg, so it is not
 * duplicated here.
 *
 * <p>Contract, exactly as C: the kernel rc rides back verbatim (0 or
 * -1); the {@link DeviceErrno} cell is published from the FFM
 * capture exactly on -1 and preserved otherwise, so the Haskell
 * {@code throwErrnoIfMinus1} wrappers observe the real errno. Both
 * lanes must fit the signed {@code int32} C-int range before
 * narrowing (never truncated, mirroring {@link PosixPidOps#kill});
 * any int32 pgid/sig is the kernel's to judge (ESRCH/EINVAL/-1),
 * exactly as C. {@code raise} is the plain libc {@code raise(sig)}
 * with no mask surgery: {@link PosixSignalOps#raiseMasked} is the
 * distinct masked-raise facility (it blocks the signo first and
 * refuses SIGKILL/SIGSTOP), which would not reproduce
 * {@code c_raise} semantics, so the unmasked leg lives here.
 * Binding is lazy per symbol through {@link PosixLibcLookup}
 * candidates with the {@link PosixFdOps} native-access gate, house
 * style.
 */
public final class PosixSignalSendOps {
  private PosixSignalSendOps() {}

  @SuppressWarnings("restricted")
  private static final java.lang.foreign.StructLayout CAPTURE_LAYOUT =
      Linker.Option.captureStateLayout();

  private static volatile MethodHandle killpgHandle;
  private static volatile MethodHandle raiseHandle;

  private static int narrow(String leg, String lane, long value) {
    if (value < Integer.MIN_VALUE || value > Integer.MAX_VALUE) {
      throw new IllegalStateException(
          "REFUSED: PosixSignalSendOps." + leg + " " + lane + " " + value
              + " outside signed 32-bit C-int range; refusing to narrow");
    }
    return (int) value;
  }

  @SuppressWarnings("restricted")
  private static MethodHandle bindHandle(String leg, FunctionDescriptor desc) {
    PosixFdOps.requireNativeProfile();
    for (String candidate : PosixLibcLookup.candidates()) {
      SymbolLookup lookup;
      try {
        lookup = SymbolLookup.libraryLookup(candidate, Arena.global());
      } catch (RuntimeException e) {
        continue;
      }
      var found = lookup.find(leg);
      if (found.isPresent()) {
        try {
          return Linker.nativeLinker().downcallHandle(
              found.get(), desc, Linker.Option.captureCallState("errno"));
        } catch (RuntimeException e) {
          return null;
        }
      }
    }
    return null;
  }

  @SuppressWarnings("restricted")
  private static MethodHandle killpgOp() {
    MethodHandle h = killpgHandle;
    if (h == null) {
      synchronized (PosixSignalSendOps.class) {
        h = killpgHandle;
        if (h == null) {
          h = bindHandle("killpg", FunctionDescriptor.of(
              ValueLayout.JAVA_INT, ValueLayout.JAVA_INT, ValueLayout.JAVA_INT));
          killpgHandle = h;
        }
      }
    }
    if (h == null) {
      throw new IllegalStateException(
          "REFUSED: PosixSignalSendOps.killpg has no libc killpg binding on this JVM");
    }
    return h;
  }

  @SuppressWarnings("restricted")
  private static MethodHandle raiseOp() {
    MethodHandle h = raiseHandle;
    if (h == null) {
      synchronized (PosixSignalSendOps.class) {
        h = raiseHandle;
        if (h == null) {
          h = bindHandle("raise", FunctionDescriptor.of(
              ValueLayout.JAVA_INT, ValueLayout.JAVA_INT));
          raiseHandle = h;
        }
      }
    }
    if (h == null) {
      throw new IllegalStateException(
          "REFUSED: PosixSignalSendOps.raise has no libc raise binding on this JVM");
    }
    return h;
  }

  /**
   * {@code killpg(pgid, sig)}: pgid 0 means the caller's own process
   * group, sig 0 is the existence probe; both are the kernel's to
   * judge.
   *
   * @return 0 on success, -1 with errno set on kernel failure
   */
  @SuppressWarnings("restricted")
  public static int killpg(long pgid, long sig) {
    int p = narrow("killpg", "pgid", pgid);
    int s = narrow("killpg", "sig", sig);
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment state = arena.allocate(CAPTURE_LAYOUT);
      try {
        int rc = (int) killpgOp().invokeExact(state, p, s);
        if (rc == -1) {
          DeviceErrno.set(state.get(ValueLayout.JAVA_INT, 0L));
        }
        return rc;
      } catch (InterruptedException e) {
        Thread.currentThread().interrupt();
        DeviceErrno.set(DeviceErrno.EINTR);
        return -1;
      } catch (Throwable t) {
        throw new IllegalStateException(
            "REFUSED: PosixSignalSendOps.killpg downcall failed: " + t, t);
      }
    }
  }

  /**
   * Plain {@code raise(sig)} against the calling thread.
   *
   * @return 0 on success, -1 with errno set on kernel failure
   */
  @SuppressWarnings("restricted")
  public static int raise(long sig) {
    int s = narrow("raise", "sig", sig);
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment state = arena.allocate(CAPTURE_LAYOUT);
      try {
        int rc = (int) raiseOp().invokeExact(state, s);
        if (rc == -1) {
          DeviceErrno.set(state.get(ValueLayout.JAVA_INT, 0L));
        }
        return rc;
      } catch (InterruptedException e) {
        Thread.currentThread().interrupt();
        DeviceErrno.set(DeviceErrno.EINTR);
        return -1;
      } catch (Throwable t) {
        throw new IllegalStateException(
            "REFUSED: PosixSignalSendOps.raise downcall failed: " + t, t);
      }
    }
  }
}
