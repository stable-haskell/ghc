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
}
