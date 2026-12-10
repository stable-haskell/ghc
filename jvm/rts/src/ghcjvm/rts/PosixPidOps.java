// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Pure-JDK leg for the pinned {@code getpid} foreign operation
 * (W262-01).
 *
 * <p>GHC 9.14 {@code GHC.Internal.System.Posix.Internals} declares
 * {@code foreign import ccall unsafe "getpid" c_getpid :: IO CPid}
 * ({@code CPid} is {@code CInt} on the pinned Unix profile), so the
 * JSTG foreign op reaches the compiler as {@code (void#) -> int32}.
 * The native call never blocks, touches no errno cell, and needs no
 * downcall: the answer is the current process id, which the JDK
 * exposes without any unsafe or native-API surface through {@link
 * ProcessHandle#current()} {@code .pid()}.
 *
 * <p>Fail closed: a non-positive pid, or one that does not fit the
 * {@code int32} lane ({@code CPid}/{@code CInt}), raises {@link
 * IllegalStateException} instead of truncating or returning a bogus
 * {@code 0}/{@code -1} that callers could mistake for a real pid.
 */
public final class PosixPidOps {
  private PosixPidOps() {}

  /** Current process id as a positive {@code int32}. */
  public static int getpid() {
    long pid = ProcessHandle.current().pid();
    if (pid <= 0L || pid > Integer.MAX_VALUE) {
      throw new IllegalStateException(
          "REFUSED: PosixPidOps.getpid pid does not fit a positive int32: " + pid);
    }
    return (int) pid;
  }

  /**
   * {@code kill(pid, sig)} leg for the pinned unix {@code c_kill}
   * ({@code CPid -> CInt -> IO CInt}, w271-s3e; {@code signalProcess}):
   * both lanes must fit the signed {@code int32} C-int range before
   * narrowing (never truncated, mirroring {@link SignalInstallOps});
   * the kernel rc rides back verbatim (0 or -1) with the
   * {@link DeviceErrno} cell set exactly on -1 by the delegate. Any
   * int32 pid/sig is the kernel's to judge (ESRCH/EINVAL/-1), exactly
   * as C. The pure profile refuses loudly in the delegate.
   *
   * @return 0 on delivery, -1 with errno set on kernel failure
   */
  public static int kill(long pid, long sig) {
    if (pid < Integer.MIN_VALUE || pid > Integer.MAX_VALUE) {
      throw new IllegalStateException(
          "REFUSED: PosixPidOps.kill pid " + pid
              + " outside signed 32-bit C-int range; refusing to narrow");
    }
    if (sig < Integer.MIN_VALUE || sig > Integer.MAX_VALUE) {
      throw new IllegalStateException(
          "REFUSED: PosixPidOps.kill sig " + sig
              + " outside signed 32-bit C-int range; refusing to narrow");
    }
    return SignalTerminal.killPid((int) pid, (int) sig);
  }
}
