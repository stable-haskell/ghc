// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Exact FFM legs for the eight pinned identity foreign ops
 * {@code getuid}, {@code geteuid}, {@code getgid}, {@code getegid},
 * {@code getpgrp}, {@code getpgid}, {@code getppid} and {@code sysconf}
 * (all {@code ccall unsafe static} in unix-2.8.8.0 / directory).
 *
 * <p>Note [Posix Identity Ops Narrow Family]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * The pinned Haskell shapes are {@code IO CUid}/{@code IO CGid}
 * (word32 results, unsigned-widened from the raw int32 lane so the
 * {@code (uid_t)-1} sentinel rides as 4294967295 exactly like C),
 * {@code IO CPid} and {@code CPid -> IO CPid} (signed int32 lane,
 * {@code -1} plus captured errno on kernel failure for {@code
 * getpgid} only; {@code getpgrp}/{@code getppid} have no failure
 * return), and {@code CInt -> IO CLong} for {@code sysconf} (the
 * {@code name} argument rides verbatim; {@code -1} publishes the
 * captured errno). No setters ({@code setuid} and friends) exist in
 * this class, no arbitrary symbol is resolved, and no raw pointer
 * crosses the seam: every downcall is bound through {@link
 * PosixLibcLookup#candidates()} (explicit {@code libraryLookup}
 * against the frozen candidates only, never {@code defaultLookup})
 * with the errno capture state leading each call, on the pinned
 * LP64 Darwin/Linux profiles only. Binding is lazy and per symbol;
 * an unbound symbol refuses loudly at its own leg. This class
 * deliberately does not delegate to {@link PosixPidOps}: the family
 * is owned narrowly here so the production foreign table names one
 * owner per pinned label. Binding additionally requires the
 * selected native profile (`PosixFdOps.requireNativeProfile()`): a
 * VM native-access grant alone never binds these symbols in a pure
 * run, exactly like the `PosixFdOps` lazy families.
 */
public final class PosixIdentityOps {
  private PosixIdentityOps() {}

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
          "REFUSED: PosixIdentityOps has no pinned profile for null os/arch");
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
        "REFUSED: PosixIdentityOps has no pinned LP64 profile for os.name="
            + os + " os.arch=" + arch);
  }

  /** The pinned profile for this JVM; refuses loudly elsewhere. */
  static String profile() {
    return profileFor(
        System.getProperty("os.name", ""), System.getProperty("os.arch", ""));
  }

  /** Captured-state layout ({@code struct{int errno}}); the state segment leads each call. */
  @SuppressWarnings("restricted")
  private static final java.lang.foreign.StructLayout CAPTURE_LAYOUT =
      java.lang.foreign.Linker.Option.captureStateLayout();

  private static final int ID_GETUID = 0;
  private static final int ID_GETEUID = 1;
  private static final int ID_GETGID = 2;
  private static final int ID_GETEGID = 3;
  private static final int ID_GETPGRP = 4;
  private static final int ID_GETPGID = 5;
  private static final int ID_GETPPID = 6;
  private static final int ID_SYSCONF = 7;

  /** First candidate providing each family symbol wins; handles built once, lazily. */
  private static volatile java.lang.invoke.MethodHandle[] identityHandles;

  @SuppressWarnings("restricted")
  private static java.lang.invoke.MethodHandle[] identityHandles() {
    java.lang.invoke.MethodHandle[] h = identityHandles;
    if (h != null) {
      return h;
    }
    synchronized (PosixIdentityOps.class) {
      h = identityHandles;
      if (h != null) {
        return h;
      }
      profile();
      PosixFdOps.requireNativeProfile();
      String[] logical = {
        "getuid", "geteuid", "getgid", "getegid",
        "getpgrp", "getpgid", "getppid", "sysconf",
      };
      java.lang.foreign.FunctionDescriptor idDesc = java.lang.foreign.FunctionDescriptor.of(
          java.lang.foreign.ValueLayout.JAVA_INT);
      java.lang.foreign.FunctionDescriptor[] descs = {
        idDesc, idDesc, idDesc, idDesc, idDesc,
        java.lang.foreign.FunctionDescriptor.of(
            java.lang.foreign.ValueLayout.JAVA_INT, java.lang.foreign.ValueLayout.JAVA_INT),
        idDesc,
        java.lang.foreign.FunctionDescriptor.of(
            java.lang.foreign.ValueLayout.JAVA_LONG, java.lang.foreign.ValueLayout.JAVA_INT),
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
      identityHandles = h;
      return h;
    }
  }

  private static java.lang.invoke.MethodHandle identityOp(int index, String facade) {
    java.lang.invoke.MethodHandle h = identityHandles()[index];
    if (h == null) {
      throw new IllegalStateException(
          "REFUSED: PosixIdentityOps." + facade + " has no libc " + facade
              + " binding on this JVM");
    }
    return h;
  }

  /** True when every family symbol is bound on this JVM. */
  public static boolean allBound() {
    java.lang.invoke.MethodHandle[] h = identityHandles();
    for (java.lang.invoke.MethodHandle handle : h) {
      if (handle == null) {
        return false;
      }
    }
    return true;
  }

  /**
   * Unsigned widening of one {@code uid_t}/{@code gid_t} lane: the raw
   * int32 bits are the C value verbatim, so {@code (uid_t)-1} reads
   * 4294967295L, never a sign-extended -1. Package seam for hermetic
   * assertion (no syscall needed).
   */
  static long checkedId(int raw) {
    return raw & 0xffff_ffffL;
  }

  /** {@code uid_t getuid(void)}: real user id, unsigned widened. No failure return in C. */
  public static long getuid() {
    return invokeId(ID_GETUID, "getuid");
  }

  /** {@code uid_t geteuid(void)}: effective user id, unsigned widened. No failure return in C. */
  public static long geteuid() {
    return invokeId(ID_GETEUID, "geteuid");
  }

  /** {@code gid_t getgid(void)}: real group id, unsigned widened. No failure return in C. */
  public static long getgid() {
    return invokeId(ID_GETGID, "getgid");
  }

  /** {@code gid_t getegid(void)}: effective group id, unsigned widened. No failure return in C. */
  public static long getegid() {
    return invokeId(ID_GETEGID, "getegid");
  }

  private static long invokeId(int index, String facade) {
    try (var arena = java.lang.foreign.Arena.ofConfined()) {
      java.lang.foreign.MemorySegment state = arena.allocate(CAPTURE_LAYOUT);
      int raw = (int) identityOp(index, facade).invokeExact(state);
      return checkedId(raw);
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      throw new IllegalStateException(
          "REFUSED: PosixIdentityOps." + facade + " interrupted during downcall", e);
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable e) {
      throw new IllegalStateException(
          "REFUSED: PosixIdentityOps." + facade + " downcall failed: " + e, e);
    }
  }

  /**
   * {@code pid_t getpgrp(void)}: process-group id of the calling
   * process, raw int32 lane verbatim. POSIX {@code getpgrp} takes no
   * pid argument (that is {@link #getpgid}) and has no failure return.
   */
  public static int getpgrp() {
    return invokePid(ID_GETPGRP, "getpgrp");
  }

  /** {@code pid_t getppid(void)}: parent process id, raw int32 lane verbatim. No failure return in C. */
  public static int getppid() {
    return invokePid(ID_GETPPID, "getppid");
  }

  private static int invokePid(int index, String facade) {
    try (var arena = java.lang.foreign.Arena.ofConfined()) {
      java.lang.foreign.MemorySegment state = arena.allocate(CAPTURE_LAYOUT);
      return (int) identityOp(index, facade).invokeExact(state);
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      throw new IllegalStateException(
          "REFUSED: PosixIdentityOps." + facade + " interrupted during downcall", e);
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable e) {
      throw new IllegalStateException(
          "REFUSED: PosixIdentityOps." + facade + " downcall failed: " + e, e);
    }
  }

  /**
   * {@code pid_t getpgid(pid_t pid)}: process-group id for {@code pid}
   * (0 = the calling process), or -1 with the captured errno published
   * to {@link DeviceErrno} (EINVAL when the capture is empty; EINTR on
   * a Java interrupt, flag restored) exactly like C. Any int32 pid
   * rides to the kernel verbatim; success preserves the errno cell.
   * The raw signed lane rides back verbatim (never unsigned-widened).
   */
  public static int getpgid(int pid) {
    try (var arena = java.lang.foreign.Arena.ofConfined()) {
      java.lang.foreign.MemorySegment state = arena.allocate(CAPTURE_LAYOUT);
      int rc = (int) identityOp(ID_GETPGID, "getpgid").invokeExact(state, pid);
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
          "REFUSED: PosixIdentityOps.getpgid downcall failed: " + e, e);
    }
  }

  /**
   * {@code long sysconf(int name)}: the {@code name} argument rides
   * verbatim (any int32 {@code _SC_*} value is the kernel's to judge).
   * Success rides back verbatim with the errno cell preserved, like C;
   * -1 publishes the captured errno (EINVAL when the capture is empty;
   * EINTR on a Java interrupt, flag restored) and rides back as -1,
   * exactly how C callers disambiguate sysconf errors.
   */
  public static long sysconf(int name) {
    try (var arena = java.lang.foreign.Arena.ofConfined()) {
      java.lang.foreign.MemorySegment state = arena.allocate(CAPTURE_LAYOUT);
      long rc = (long) identityOp(ID_SYSCONF, "sysconf").invokeExact(state, name);
      if (rc < 0L) {
        int captured = state.get(java.lang.foreign.ValueLayout.JAVA_INT, 0L);
        DeviceErrno.set(captured != 0 ? captured : DeviceErrno.EINVAL);
        return -1L;
      }
      return rc;
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      DeviceErrno.set(DeviceErrno.EINTR);
      return -1L;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable e) {
      throw new IllegalStateException(
          "REFUSED: PosixIdentityOps.sysconf downcall failed: " + e, e);
    }
  }
}
