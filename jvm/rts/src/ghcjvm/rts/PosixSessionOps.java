// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Exact FFM legs for the three pinned session foreign ops
 * {@code setpgid}, {@code setsid} and {@code getsid} (all
 * {@code ccall unsafe static} in unix-2.8.8.0,
 * {@code System.Posix.Process.Common}):
 * {@code c_setpgid :: CPid -> CPid -> IO CInt},
 * {@code c_setsid :: IO CPid} and
 * {@code c_getsid :: CPid -> IO CPid} (pinned JSTG: int32 args behind
 * the state token for {@code setpgid}/{@code getsid}, none for
 * {@code setsid}; int32 result for all three). {@code getsid(pid)}
 * returns the session id of {@code pid} (0 = the calling process),
 * or -1 with errno (ESRCH for a dead pid, EINVAL for a negative one)
 * exactly like C; unlike the setters it judges any pid in the
 * kernel, because a read has no process-identity side effect.
 *
 * <p>Note [Posix Session Ops Own Process Only]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * Both calls mutate process-group/session identity, so this family is
 * narrower than the {@link PosixPriorityOps} sibling: {@code setpgid}
 * refuses loudly before any downcall unless {@code pid} is {@code 0}
 * (the calling process) or the calling process's own pid, and unless
 * {@code pgid >= 0} ({@code 0} = the target's own pid). A positive
 * {@code pgid} rides to the kernel verbatim (it judges EINVAL/EACCES/
 * EPERM exactly as C, e.g. a pgid in another session); no other
 * process is ever the {@code setpgid} target here, and no signal is
 * sent by this class. {@code setsid} by definition acts only on the
 * calling process. Success (including a legitimate {@code setsid}
 * result equal to the own pid) preserves the {@link DeviceErrno}
 * cell; {@code -1} publishes the captured errno (EINVAL placeholder
 * when the capture is empty, EINTR on a Java interrupt with the flag
 * restored) exactly as the pinned {@code throwErrnoIfMinus1} /
 * {@code throwErrnoIfMinus1_} wrappers expect. Binding is lazy
 * through {@link PosixLibcLookup#candidates()} with FFM
 * {@code captureCallState("errno")} on the pinned LP64
 * Darwin/Linux profiles only; an unbound symbol refuses loudly at
 * its own leg. Callers (and tests) that must not disturb a host
 * process run these legs only in their own isolated process.
 */
public final class PosixSessionOps {
  private PosixSessionOps() {}

  /** The pinned profile names returned by {@link #profileFor}. */
  static final String DARWIN64 = "darwin64";
  static final String LINUX64 = "linux64";

  /**
   * The pinned LP64 profile for an explicit {@code os.name}/
   * {@code os.arch} probe: {@code darwin64} on Darwin, {@code linux64}
   * on Linux, refusal elsewhere (including null probes and non-LP64
   * arches). Package seam for hermetic checks.
   */
  static String profileFor(String os, String arch) {
    if (os == null || arch == null) {
      throw new IllegalStateException(
          "REFUSED: PosixSessionOps has no pinned profile for null os/arch");
    }
    String lower = os.toLowerCase(java.util.Locale.ROOT);
    boolean lp64 = arch.equals("aarch64") || arch.equals("arm64")
        || arch.equals("x86_64") || arch.equals("amd64");
    if ((lower.contains("mac") || lower.contains("darwin")) && lp64) {
      return DARWIN64;
    }
    if (lower.contains("linux") && lp64) {
      return LINUX64;
    }
    throw new IllegalStateException(
        "REFUSED: PosixSessionOps has no pinned LP64 profile for os.name="
            + os + " os.arch=" + arch);
  }

  /** The pinned profile for this JVM; refuses loudly elsewhere. */
  static String profile() {
    return profileFor(
        System.getProperty("os.name", ""), System.getProperty("os.arch", ""));
  }

  /**
   * True exactly when {@code pid} names the calling process in C
   * terms: {@code 0} or the own pid. Package seam for hermetic
   * assertion (no syscall needed).
   */
  static boolean isOwnPid(int pid, int ownPid) {
    return pid == 0 || pid == ownPid;
  }

  /** Captured-state layout ({@code struct{int errno}}); the state segment leads each call. */
  @SuppressWarnings("restricted")
  private static final java.lang.foreign.StructLayout CAPTURE_LAYOUT =
      java.lang.foreign.Linker.Option.captureStateLayout();

  private static final int ID_SETPGID = 0;
  private static final int ID_SETSID = 1;
  private static final int ID_GETSID = 2;

  /** First candidate providing each family symbol wins; handles built once, lazily. */
  private static volatile java.lang.invoke.MethodHandle[] sessionHandles;

  @SuppressWarnings("restricted")
  private static java.lang.invoke.MethodHandle[] sessionHandles() {
    java.lang.invoke.MethodHandle[] h = sessionHandles;
    if (h != null) {
      return h;
    }
    synchronized (PosixSessionOps.class) {
      h = sessionHandles;
      if (h != null) {
        return h;
      }
      profile();
      PosixFdOps.requireNativeProfile();
      String[] logical = {"setpgid", "setsid", "getsid"};
      java.lang.foreign.ValueLayout.OfInt intDesc =
          java.lang.foreign.ValueLayout.JAVA_INT;
      java.lang.foreign.FunctionDescriptor[] descs = {
        java.lang.foreign.FunctionDescriptor.of(intDesc, intDesc, intDesc),
        java.lang.foreign.FunctionDescriptor.of(intDesc),
        java.lang.foreign.FunctionDescriptor.of(intDesc, intDesc),
      };
      java.lang.foreign.Linker.Option capture =
          java.lang.foreign.Linker.Option.captureCallState("errno");
      h = new java.lang.invoke.MethodHandle[logical.length];
      for (int i = 0; i < logical.length; i++) {
        for (String candidate : PosixLibcLookup.candidates()) {
          java.lang.foreign.SymbolLookup lookup;
          try {
            lookup = java.lang.foreign.SymbolLookup.libraryLookup(
                candidate, java.lang.foreign.Arena.global());
          } catch (RuntimeException e) {
            continue;
          }
          var found = lookup.find(logical[i]);
          if (found.isPresent()) {
            try {
              h[i] = java.lang.foreign.Linker.nativeLinker().downcallHandle(
                  found.get(), descs[i], capture);
            } catch (RuntimeException e) {
              h[i] = null;
            }
            break;
          }
        }
      }
      sessionHandles = h;
      return h;
    }
  }

  private static java.lang.invoke.MethodHandle sessionOp(int index, String facade) {
    java.lang.invoke.MethodHandle h = sessionHandles()[index];
    if (h == null) {
      throw new IllegalStateException(
          "REFUSED: PosixSessionOps." + facade + " has no libc " + facade
              + " binding on this JVM");
    }
    return h;
  }

  /** True when every family symbol is bound on this JVM. */
  public static boolean allBound() {
    java.lang.invoke.MethodHandle[] h = sessionHandles();
    for (java.lang.invoke.MethodHandle handle : h) {
      if (handle == null) {
        return false;
      }
    }
    return true;
  }

  /**
   * {@code int setpgid(pid_t pid, pid_t pgid)}: set the process-group
   * id of the target to {@code pgid}. Only the calling process may be
   * targeted ({@code pid == 0} or the own pid); any other pid
   * (including negative values) and any negative {@code pgid} refuse
   * loudly before any downcall, with the errno cell preserved.
   * Returns 0 on success (errno cell preserved) or -1 with the
   * captured errno published to {@link DeviceErrno} (EINVAL when the
   * capture is empty; EINTR on a Java interrupt, flag restored).
   */
  public static int setpgid(int pid, int pgid) {
    int own = PosixPidOps.getpid();
    if (!isOwnPid(pid, own)) {
      throw new IllegalStateException(
          "REFUSED: PosixSessionOps.setpgid pid " + pid
              + " is not the calling process (own pid " + own + ")");
    }
    if (pgid < 0) {
      throw new IllegalStateException(
          "REFUSED: PosixSessionOps.setpgid pgid " + pgid + " is negative");
    }
    try (var arena = java.lang.foreign.Arena.ofConfined()) {
      java.lang.foreign.MemorySegment state = arena.allocate(CAPTURE_LAYOUT);
      int rc = (int) sessionOp(ID_SETPGID, "setpgid").invokeExact(state, pid, pgid);
      if (rc < 0) {
        int captured = state.get(java.lang.foreign.ValueLayout.JAVA_INT, 0L);
        DeviceErrno.set(captured != 0 ? captured : DeviceErrno.EINVAL);
        return -1;
      }
      return rc;
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      DeviceErrno.set(DeviceErrno.EINTR);
      return -1;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable e) {
      throw new IllegalStateException(
          "REFUSED: PosixSessionOps.setpgid downcall failed: " + e, e);
    }
  }

  /**
   * {@code pid_t setsid(void)}: create a new session with the calling
   * process as leader and return its (own) pid, or -1 with the
   * captured errno published to {@link DeviceErrno} (EINVAL when the
   * capture is empty; EINTR on a Java interrupt, flag restored);
   * success preserves the cell. EPERM (already a process-group
   * leader) is the kernel's verdict, exactly as C.
   */
  public static int setsid() {
    try (var arena = java.lang.foreign.Arena.ofConfined()) {
      java.lang.foreign.MemorySegment state = arena.allocate(CAPTURE_LAYOUT);
      int rc = (int) sessionOp(ID_SETSID, "setsid").invokeExact(state);
      if (rc < 0) {
        int captured = state.get(java.lang.foreign.ValueLayout.JAVA_INT, 0L);
        DeviceErrno.set(captured != 0 ? captured : DeviceErrno.EINVAL);
        return -1;
      }
      return rc;
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      DeviceErrno.set(DeviceErrno.EINTR);
      return -1;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable e) {
      throw new IllegalStateException(
          "REFUSED: PosixSessionOps.setsid downcall failed: " + e, e);
    }
  }

  /**
   * {@code pid_t getsid(pid_t pid)}: session id of {@code pid}
   * (0 = the calling process), or -1 with the captured errno
   * published to {@link DeviceErrno} (EINVAL placeholder when the
   * capture is empty; EINTR on a Java interrupt, flag restored);
   * success preserves the cell. Any int32 pid rides to the kernel
   * verbatim (ESRCH for a dead pid, EINVAL for a negative one),
   * exactly as C: this read judges no process-identity scope,
   * unlike {@link #setpgid}.
   */
  public static int getsid(int pid) {
    try (var arena = java.lang.foreign.Arena.ofConfined()) {
      java.lang.foreign.MemorySegment state = arena.allocate(CAPTURE_LAYOUT);
      int rc = (int) sessionOp(ID_GETSID, "getsid").invokeExact(state, pid);
      if (rc < 0) {
        int captured = state.get(java.lang.foreign.ValueLayout.JAVA_INT, 0L);
        DeviceErrno.set(captured != 0 ? captured : DeviceErrno.EINVAL);
        return -1;
      }
      return rc;
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      DeviceErrno.set(DeviceErrno.EINTR);
      return -1;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable e) {
      throw new IllegalStateException(
          "REFUSED: PosixSessionOps.getsid downcall failed: " + e, e);
    }
  }
}
