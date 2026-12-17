// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Exact FFM legs for the three pinned priority foreign ops
 * {@code getpriority}, {@code setpriority} and {@code nice}
 * (all {@code ccall unsafe static} in unix-2.8.8.0,
 * {@code System.Posix.Process.Common}).
 *
 * <p>Note [Posix Priority Ops Narrow Family]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * The pinned Haskell shapes are {@code CInt -> CInt -> IO CInt}
 * ({@code c_getpriority}), {@code CInt -> CInt -> CInt -> IO CInt}
 * ({@code c_setpriority}) and {@code CInt -> IO CInt} ({@code c_nice}),
 * so every argument and the result ride the signed int32 lane
 * verbatim (any int32 {@code which}/{@code who}/{@code prio}/{@code incr}
 * is the kernel's to judge; nothing is clamped or narrowed here,
 * matching the {@code throwErrnoIfMinus1} callers in the pinned
 * {@code unix} wrappers). No arbitrary symbol is resolved and no raw
 * pointer crosses the seam: every downcall is bound through
 * {@link PosixLibcLookup#candidates()} (explicit {@code libraryLookup}
 * against the frozen candidates only, never {@code defaultLookup})
 * with the errno capture state leading each call, on the pinned LP64
 * Darwin/Linux profiles only. Binding is lazy and per symbol; an
 * unbound symbol refuses loudly at its own leg.
 *
 * <p>Errno discipline is the POSIX value discipline, not a bare
 * sign test: {@code getpriority} and {@code nice} can legitimately
 * return {@code -1} (a priority of -1), so {@code -1} is an error
 * only when the captured errno is non-zero; a captured-zero {@code -1}
 * rides back verbatim with the {@link DeviceErrno} cell preserved,
 * exactly as a C caller distinguishes the two by clearing errno
 * before the call. That clearing is load-bearing here, not
 * ceremonial: the FFM errno capture copies the <em>calling thread's</em>
 * errno into the capture segment after the downcall, so a stale
 * errno from an earlier unrelated failure would otherwise
 * masquerade a legitimate priority of -1 as an error (observed
 * live on Darwin: a successful call captures the previous call's
 * EINVAL verbatim). {@link #zeroThreadErrno} therefore writes 0
 * through libc's errno location ({@code __error} on Darwin,
 * {@code __errno_location} on Linux) before {@code getpriority}/
 * {@code nice}, and refuses loudly when no such binding exists
 * rather than guessing. {@code setpriority} returns only 0/-1, so its
 * {@code -1} always publishes the captured errno (EINVAL when the
 * capture is empty). Success (any non-error value) preserves the
 * cell. A Java interrupt on {@code setpriority} publishes EINTR and
 * answers -1 (the kernel call may not have run); on
 * {@code getpriority}/{@code nice} the same interrupt refuses loudly
 * instead of fabricating a priority value.
 */
public final class PosixPriorityOps {
  private PosixPriorityOps() {}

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
          "REFUSED: PosixPriorityOps has no pinned profile for null os/arch");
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
        "REFUSED: PosixPriorityOps has no pinned LP64 profile for os.name="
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

  private static final int ID_GETPRIORITY = 0;
  private static final int ID_SETPRIORITY = 1;
  private static final int ID_NICE = 2;

  /** First candidate providing each family symbol wins; handles built once, lazily. */
  private static volatile java.lang.invoke.MethodHandle[] priorityHandles;

  @SuppressWarnings("restricted")
  private static java.lang.invoke.MethodHandle[] priorityHandles() {
    java.lang.invoke.MethodHandle[] h = priorityHandles;
    if (h != null) {
      return h;
    }
    synchronized (PosixPriorityOps.class) {
      h = priorityHandles;
      if (h != null) {
        return h;
      }
      profile();
      PosixFdOps.requireNativeProfile();
      String[] logical = {"getpriority", "setpriority", "nice"};
      java.lang.foreign.ValueLayout.OfInt intDesc =
          java.lang.foreign.ValueLayout.JAVA_INT;
      java.lang.foreign.FunctionDescriptor[] descs = {
        java.lang.foreign.FunctionDescriptor.of(intDesc, intDesc, intDesc),
        java.lang.foreign.FunctionDescriptor.of(intDesc, intDesc, intDesc, intDesc),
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
      priorityHandles = h;
      return h;
    }
  }

  /** Errno-location handle ({@code __error} / {@code __errno_location}); null until bound. */
  private static volatile java.lang.invoke.MethodHandle errnoLocationHandle;
  private static volatile boolean errnoLocationTried;

  @SuppressWarnings("restricted")
  private static java.lang.invoke.MethodHandle errnoLocationOp(String facade) {
    java.lang.invoke.MethodHandle h = errnoLocationHandle;
    if (h == null && !errnoLocationTried) {
      synchronized (PosixPriorityOps.class) {
        if (!errnoLocationTried) {
          h = bindErrnoLocation();
          errnoLocationHandle = h;
          errnoLocationTried = true;
        }
      }
      h = errnoLocationHandle;
    }
    if (h == null) {
      throw new IllegalStateException(
          "REFUSED: PosixPriorityOps." + facade + " has no errno-location binding"
              + " (__error/__errno_location) to clear thread errno before the ambiguous -1 call");
    }
    return h;
  }

  /** First allowlisted candidate providing an errno-location symbol wins; null when unbound. */
  @SuppressWarnings("restricted")
  private static java.lang.invoke.MethodHandle bindErrnoLocation() {
    java.lang.foreign.FunctionDescriptor desc =
        java.lang.foreign.FunctionDescriptor.of(java.lang.foreign.ValueLayout.ADDRESS);
    for (String candidate : PosixLibcLookup.candidates()) {
      java.lang.foreign.SymbolLookup lookup;
      try {
        lookup = java.lang.foreign.SymbolLookup.libraryLookup(
            candidate, java.lang.foreign.Arena.global());
      } catch (RuntimeException e) {
        continue;
      }
      for (String symbol : new String[] {"__error", "__errno_location"}) {
        var found = lookup.find(symbol);
        if (found.isPresent()) {
          try {
            return java.lang.foreign.Linker.nativeLinker().downcallHandle(found.get(), desc);
          } catch (RuntimeException e) {
            return null;
          }
        }
      }
    }
    return null;
  }

  /**
   * The C idiom {@code errno = 0;} for the calling thread: write 0
   * through libc's errno location so the FFM capture after an
   * ambiguous {@code -1} return reads the kernel's errno for THIS
   * call, never a stale thread errno. Package seam for checks.
   */
  @SuppressWarnings("restricted")
  static void zeroThreadErrno(String facade) {
    java.lang.invoke.MethodHandle h = errnoLocationOp(facade);
    try {
      java.lang.foreign.MemorySegment p =
          ((java.lang.foreign.MemorySegment) h.invokeExact()).reinterpret(4L);
      p.set(java.lang.foreign.ValueLayout.JAVA_INT, 0L, 0);
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      throw new IllegalStateException(
          "REFUSED: PosixPriorityOps." + facade + " interrupted clearing thread errno", e);
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable e) {
      throw new IllegalStateException(
          "REFUSED: PosixPriorityOps." + facade + " thread errno clear failed: " + e, e);
    }
  }

  private static java.lang.invoke.MethodHandle priorityOp(int index, String facade) {
    java.lang.invoke.MethodHandle h = priorityHandles()[index];
    if (h == null) {
      throw new IllegalStateException(
          "REFUSED: PosixPriorityOps." + facade + " has no libc " + facade
              + " binding on this JVM");
    }
    return h;
  }

  /** True when every family symbol is bound on this JVM. */
  public static boolean allBound() {
    java.lang.invoke.MethodHandle[] h = priorityHandles();
    for (java.lang.invoke.MethodHandle handle : h) {
      if (handle == null) {
        return false;
      }
    }
    return true;
  }

  /**
   * True exactly when {@code rc} is a kernel error under the POSIX
   * value discipline: {@code -1} with a non-zero captured errno.
   * A captured-zero {@code -1} is the legitimate priority -1.
   * Package seam for hermetic assertion (no syscall needed).
   */
  static boolean isErrorResult(int rc, int capturedErrno) {
    return rc == -1 && capturedErrno != 0;
  }

  /**
   * {@code int getpriority(int which, int who)}: the lowest nice
   * value (-20..19) of the {@code which} target ({@code who} senses
   * per {@code which}: 0 = calling process/process group/user).
   * A kernel error answers -1 with the captured errno published to
   * {@link DeviceErrno}; a legitimate priority of -1 (captured errno
   * zero) rides back verbatim with the cell preserved, exactly as C.
   */
  public static int getpriority(int which, int who) {
    zeroThreadErrno("getpriority");
    try (var arena = java.lang.foreign.Arena.ofConfined()) {
      java.lang.foreign.MemorySegment state = arena.allocate(CAPTURE_LAYOUT);
      int rc = (int) priorityOp(ID_GETPRIORITY, "getpriority")
          .invokeExact(state, which, who);
      int captured = state.get(java.lang.foreign.ValueLayout.JAVA_INT, 0L);
      if (isErrorResult(rc, captured)) {
        DeviceErrno.set(captured);
        return -1;
      }
      return rc;
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      throw new IllegalStateException(
          "REFUSED: PosixPriorityOps.getpriority interrupted during downcall", e);
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable e) {
      throw new IllegalStateException(
          "REFUSED: PosixPriorityOps.getpriority downcall failed: " + e, e);
    }
  }

  /**
   * {@code int setpriority(int which, int who, int prio)}: set the
   * nice value of the {@code which} target to {@code prio}. Returns
   * 0 on success (errno cell preserved) or -1 with the captured
   * errno published to {@link DeviceErrno} (EINVAL when the capture
   * is empty; EINTR on a Java interrupt, flag restored) exactly
   * like C. Never clamped here: out-of-range {@code which}/
   * {@code prio} are the kernel's to reject.
   */
  public static int setpriority(int which, int who, int prio) {
    try (var arena = java.lang.foreign.Arena.ofConfined()) {
      java.lang.foreign.MemorySegment state = arena.allocate(CAPTURE_LAYOUT);
      int rc = (int) priorityOp(ID_SETPRIORITY, "setpriority")
          .invokeExact(state, which, who, prio);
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
          "REFUSED: PosixPriorityOps.setpriority downcall failed: " + e, e);
    }
  }

  /**
   * {@code int nice(int incr)}: increment the calling process's
   * nice value by {@code incr} and return the new value. A kernel
   * error answers -1 with the captured errno published to
   * {@link DeviceErrno}; a legitimate new priority of -1 (captured
   * errno zero) rides back verbatim with the cell preserved, and
   * every other success value preserves the cell, exactly as C.
   */
  public static int nice(int incr) {
    zeroThreadErrno("nice");
    try (var arena = java.lang.foreign.Arena.ofConfined()) {
      java.lang.foreign.MemorySegment state = arena.allocate(CAPTURE_LAYOUT);
      int rc = (int) priorityOp(ID_NICE, "nice").invokeExact(state, incr);
      int captured = state.get(java.lang.foreign.ValueLayout.JAVA_INT, 0L);
      if (isErrorResult(rc, captured)) {
        DeviceErrno.set(captured);
        return -1;
      }
      return rc;
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      throw new IllegalStateException(
          "REFUSED: PosixPriorityOps.nice interrupted during downcall", e);
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable e) {
      throw new IllegalStateException(
          "REFUSED: PosixPriorityOps.nice downcall failed: " + e, e);
    }
  }
}
