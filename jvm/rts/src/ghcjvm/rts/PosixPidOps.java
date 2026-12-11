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
   * Parent process id leg for the pinned {@code getppid} foreign op
   * ({@code c_getppid :: IO CPid}, the {@link #getpid} sibling):
   * same pure-JDK shape, no downcall and no errno cell (POSIX
   * {@code getppid} has no failure return). {@code ProcessHandle}
   * reports the parent the kernel reparented to, so an orphaned
   * process reads pid 1 (init) exactly as libc does; an absent
   * parent handle therefore also reads 1 rather than a bogus 0.
   * Fail closed above the positive {@code int32} {@code CPid} lane,
   * never narrowing.
   */
  public static int getppid() {
    long ppid = ProcessHandle.current().parent().map(ProcessHandle::pid).orElse(1L);
    if (ppid <= 0L || ppid > Integer.MAX_VALUE) {
      throw new IllegalStateException(
          "REFUSED: PosixPidOps.getppid ppid does not fit a positive int32: " + ppid);
    }
    return (int) ppid;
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

  /** {@code WNOHANG} wait option (1 on Darwin and Linux). */
  public static final int WNOHANG = 1;
  /** {@code WUNTRACED} wait option (2 on Darwin and Linux). */
  public static final int WUNTRACED = 2;
  /**
   * {@code WCONTINUED} wait option: 16 on Darwin ({@code <sys/wait.h>},
   * host-verified) but 8 on Linux (asm-generic {@code <sys/wait.h>}).
   * The two profiles disagree here, so the bits are resolved per
   * platform instead of sharing one constant.
   */
  public static final int WCONTINUED = waitOptionBitsFor(
      System.getProperty("os.name", "")) & ~1 & ~2;

  /** Wait option bits accepted by {@link #waitpidStatus} on this host. */
  private static final int WAIT_OPTION_BITS = waitOptionBitsFor(
      System.getProperty("os.name", ""));

  /**
   * The {@code WNOHANG|WUNTRACED|WCONTINUED} mask for an {@code os.name}
   * probe string: Darwin selects {@code 1|2|16}, everything else the
   * Linux {@code 1|2|8}. Package seam for hermetic unit assertion.
   */
  static int waitOptionBitsFor(String osName) {
    if (osName == null) {
      throw new IllegalArgumentException("osName must be non-null");
    }
    String lower = osName.toLowerCase(java.util.Locale.ROOT);
    boolean darwin = lower.contains("mac") || lower.contains("darwin");
    return WNOHANG | WUNTRACED | (darwin ? 16 : 8);
  }

  /** Captured-state layout ({@code struct{int errno}}); the state segment leads each call. */
  @SuppressWarnings("restricted")
  private static final java.lang.foreign.StructLayout CAPTURE_LAYOUT =
      java.lang.foreign.Linker.Option.captureStateLayout();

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
              java.lang.foreign.ValueLayout.JAVA_INT),
          java.lang.foreign.Linker.Option.captureCallState("errno"));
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
   *
   * <p>Edge errnos (w288-p03): any signed {@code int32} pid rides to
   * the kernel verbatim ({@code -1} = any child, {@code 0}/{@code <-1}
   * = process-group shapes), exactly as C and as {@link #kill}; only
   * an out-of-{@code int32} lane refuses before the call. Option bits
   * outside WNOHANG|WUNTRACED|WCONTINUED publish {@code EINVAL} and
   * return {@code -1} with no downcall. On a kernel {@code -1} the
   * captured errno is published to {@link DeviceErrno} (ECHILD when
   * the capture is empty), so Haskell {@code throwErrnoIfMinus1} reads
   * the real cause; success and WNOHANG-still-running preserve the
   * cell, matching C. A Java interrupt publishes {@code EINTR} (flag
   * restored) instead of a stale cell.
   */
  public static int waitpidStatus(long pid, int options) {
    if (WAITPID == null) {
      throw new IllegalStateException(
          "REFUSED: PosixPidOps.waitpidStatus has no libc waitpid binding on this JVM");
    }
    if (pid < Integer.MIN_VALUE || pid > Integer.MAX_VALUE) {
      throw new IllegalStateException(
          "REFUSED: PosixPidOps.waitpidStatus pid " + pid + " outside signed int32 range");
    }
    if ((options & ~WAIT_OPTION_BITS) != 0) {
      DeviceErrno.set(DeviceErrno.EINVAL);
      return -1;
    }
    try (var arena = java.lang.foreign.Arena.ofConfined()) {
      java.lang.foreign.MemorySegment buf = arena.allocate(4L);
      java.lang.foreign.MemorySegment state = arena.allocate(CAPTURE_LAYOUT);
      int rc = (int) WAITPID.invokeExact(state, (int) pid, buf, options);
      if (rc == 0) {
        return -2;
      }
      if (rc < 0) {
        int captured = state.get(java.lang.foreign.ValueLayout.JAVA_INT, 0L);
        DeviceErrno.set(captured != 0 ? captured : DeviceErrno.ECHILD);
        return -1;
      }
      return buf.get(java.lang.foreign.ValueLayout.JAVA_INT, 0L);
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      DeviceErrno.set(DeviceErrno.EINTR);
      return -1;
    } catch (Throwable e) {
      if (e instanceof IllegalStateException ise) {
        throw ise;
      }
      throw new IllegalStateException("REFUSED: PosixPidOps.waitpidStatus downcall failed: " + e, e);
    }
  }
}
