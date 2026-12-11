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

  // ---- waitpid status word (w284: exact exit/signal decoding) ----
  //
  // Note [Wait status encoding]
  // ~~~~~~~~~~~~~~~~~~~~~~~~~~~
  // The kernel wait-status word (identical layout on Darwin and Linux
  // LP64) packs: low 7 bits 0 = exited, exit code in bits 8..15;
  // low 7 bits 1..0x7e = killed by that signal (bit 7 = core dumped);
  // low 7 bits 0x7f = stopped (signal in bits 8..15). Native GHC
  // System.Process reports exited as ExitFailure code (0..255) and
  // signal death as ExitFailure (-signo). Java Process.exitValue()
  // merges exit(128+n) with death by signal n, so the band mapping in
  // DirectoryAndProcessOps cannot tell them apart; only the raw
  // waitpid word can (see DirectoryAndProcessOps posix_spawn path).

  /** Decode a wait-status word to the native-GHC exit convention. */
  public static int decodeWaitStatus(int status) {
    int low = status & 0x7f;
    if (low == 0) {
      return (status >>> 8) & 0xff;
    }
    if (low != 0x7f) {
      return -low;
    }
    throw new IllegalStateException(
        "REFUSED: PosixPidOps.decodeWaitStatus stopped/continued status "
            + status + " has no ExitFailure decoding (no WUNTRACED/WCONTINUED wait)");
  }

  /** Encode an exited wait-status word (inverse of {@link #decodeWaitStatus}). */
  public static int encodeWaitStatusExited(int code) {
    if (code < 0 || code > 255) {
      throw new IllegalStateException(
          "REFUSED: PosixPidOps.encodeWaitStatusExited code " + code + " outside 0..255");
    }
    return (code & 0xff) << 8;
  }

  /** Encode a signal-death wait-status word (inverse of {@link #decodeWaitStatus}). */
  public static int encodeWaitStatusSignaled(int signo, boolean coreDump) {
    if (signo <= 0 || signo >= 0x7f) {
      throw new IllegalStateException(
          "REFUSED: PosixPidOps.encodeWaitStatusSignaled signo " + signo
              + " outside 1..126 (0x7f is the stopped marker)");
    }
    return signo | (coreDump ? 0x80 : 0);
  }

  /** Lazily-resolved libc {@code waitpid} downcall (FFM, this class only). */
  @SuppressWarnings("restricted")
  private static java.lang.invoke.MethodHandle waitpidHandle() {
    try {
      java.lang.foreign.MemorySegment sym =
          java.lang.foreign.Linker.nativeLinker().defaultLookup().find("waitpid").orElse(null);
      if (sym == null) {
        return null;
      }
      return java.lang.foreign.Linker.nativeLinker().downcallHandle(
          sym,
          java.lang.foreign.FunctionDescriptor.of(
              java.lang.foreign.ValueLayout.JAVA_INT,
              java.lang.foreign.ValueLayout.JAVA_INT,
              java.lang.foreign.ValueLayout.ADDRESS,
              java.lang.foreign.ValueLayout.JAVA_INT));
    } catch (RuntimeException | LinkageError e) {
      return null;
    }
  }

  private static final java.lang.invoke.MethodHandle WAITPID = waitpidHandle();

  /** True when the {@code waitpid} leg is bound on this JVM. */
  public static boolean waitpidAvailable() {
    return WAITPID != null;
  }

  /**
   * One {@code waitpid(pid, &status, options)} call. Returns the raw
   * wait-status word, {@code -2} when {@code WNOHANG} reports the
   * child still running, or {@code -1} on any kernel error (ECHILD
   * when already reaped elsewhere, EINTR, EINVAL). Callers poll for
   * the blocking shape so EINTR retries stay in the caller.
   */
  public static int waitpidStatus(long pid, int options) {
    if (WAITPID == null) {
      throw new IllegalStateException(
          "REFUSED: PosixPidOps.waitpidStatus has no libc waitpid binding on this JVM");
    }
    if (pid <= 0 || pid > Integer.MAX_VALUE) {
      throw new IllegalStateException(
          "REFUSED: PosixPidOps.waitpidStatus pid " + pid + " outside positive int32 range");
    }
    try (var arena = java.lang.foreign.Arena.ofConfined()) {
      java.lang.foreign.MemorySegment buf = arena.allocate(4L);
      int rc = (int) WAITPID.invokeExact((int) pid, buf, options);
      if (rc == 0) {
        return -2;
      }
      if (rc < 0) {
        return -1;
      }
      return buf.get(java.lang.foreign.ValueLayout.JAVA_INT, 0L);
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      return -1;
    } catch (Throwable e) {
      if (e instanceof IllegalStateException ise) {
        throw ise;
      }
      throw new IllegalStateException("REFUSED: PosixPidOps.waitpidStatus downcall failed: " + e, e);
    }
  }
}
