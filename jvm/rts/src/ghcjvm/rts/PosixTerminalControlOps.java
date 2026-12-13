// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Exact FFM legs for the six pinned terminal-control foreign ops
 * that had no owning RTS leg (slot tty58, Goal 0037; {@code tcdrain}
 * added by slot drain60):
 * {@code tcgetpgrp}/{@code tcsetpgrp} ({@code ccall unsafe static}
 * in unix-2.8.8.0 {@code System.Posix.Terminal.Common},
 * {@code CInt -> IO CPid} and {@code CInt -> CPid -> IO CInt},
 * {@code CPid = CInt}) and {@code tcflow}/{@code tcflush}/
 * {@code tcsendbreak} ({@code capi unsafe "termios.h ..."},
 * the mangled ZC0/ZC1/ZC3 wrappers, each
 * {@code CInt -> CInt -> IO CInt}), plus {@code tcdrain}
 * ({@code capi safe "termios.h tcdrain"}, the mangled ZC2
 * wrapper, {@code CInt -> IO CInt}; the safe spelling queues on
 * the safe-io lane in {@link SafeIoOps#tcdrainSafe}, this leg is
 * the worker downcall only).
 *
 * <p>Note [Posix Terminal Control Ops Narrow Family]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * Every argument and every result rides the signed int32 lane
 * verbatim: {@code fd}, {@code pgrp}, the {@code tcflow} action,
 * the {@code tcflush} queue selector and the {@code tcsendbreak}
 * duration are the kernel's to judge (nothing is clamped or
 * narrowed here), matching the {@code throwErrnoIfMinus1} /
 * {@code throwErrnoIfMinus1_} callers in the pinned {@code unix}
 * wrappers. No arbitrary symbol is resolved and no raw pointer
 * crosses the seam: every downcall is bound through
 * {@link PosixLibcLookup#candidates()} (explicit
 * {@code libraryLookup} against the frozen candidates only, never
 * {@code defaultLookup}) with the errno capture state leading each
 * call, on the pinned LP64 Darwin/Linux profiles only. Binding is
 * lazy and per symbol; an unbound symbol refuses loudly at its own
 * leg. The {@code safe}/{@code unsafe} distinction and the
 * {@code ccall}/{@code capi} convention live in the caller's
 * foreign signature, never here: this class owns exactly the six
 * labels above, each at the one safety the pinned corpus carries,
 * and no {@code safe} twin or plain-spelling twin is offered
 * ({@code tcdrain}'s only pinned spelling is {@code safe capi};
 * the synchronous legs here never queue, the queueing lives in
 * {@link SafeIoOps}).
 *
 * <p>Errno discipline is uniform because every leg's {@code -1}
 * is unambiguous: {@code tcgetpgrp} returns a real process-group
 * id (never {@code -1}) on success, and the other five return
 * only {@code 0}/{@code -1}. So {@code -1} always publishes the
 * captured errno to {@link DeviceErrno} (EINVAL when the capture
 * is empty), success preserves the cell, and a Java interrupt
 * publishes EINTR and answers -1 with the interrupt flag restored
 * (the kernel call may not have run), exactly as a C caller
 * clearing errno before the call and testing {@code -1} would
 * distinguish. An invalid fd therefore surfaces as {@code -1}/
 * EBADF from the kernel itself; nothing is pre-validated here.
 */
public final class PosixTerminalControlOps {
  private PosixTerminalControlOps() {}

  /** The pinned profile names returned by {@link #profileFor}. */
  static final String DARWIN64 = "darwin64";
  static final String LINUX64 = "linux64";

  /**
   * The pinned LP64 profile for an explicit {@code os.name}/
   * {@code os.arch} probe: {@code darwin64} on Darwin,
   * {@code linux64} on Linux, refusal elsewhere (including null
   * probes and non-LP64 arches). Package seam for hermetic checks.
   */
  static String profileFor(String os, String arch) {
    if (os == null || arch == null) {
      throw new IllegalStateException(
          "REFUSED: PosixTerminalControlOps has no pinned profile for null os/arch");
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
        "REFUSED: PosixTerminalControlOps has no pinned LP64 profile for os.name="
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

  private static final int ID_TCGETPGRP = 0;
  private static final int ID_TCSETPGRP = 1;
  private static final int ID_TCFLOW = 2;
  private static final int ID_TCFLUSH = 3;
  private static final int ID_TCSENDBREAK = 4;
  private static final int ID_TCDRAIN = 5;

  /** First candidate providing each family symbol wins; handles built once, lazily. */
  private static volatile java.lang.invoke.MethodHandle[] controlHandles;

  @SuppressWarnings("restricted")
  private static java.lang.invoke.MethodHandle[] controlHandles() {
    java.lang.invoke.MethodHandle[] h = controlHandles;
    if (h != null) {
      return h;
    }
    synchronized (PosixTerminalControlOps.class) {
      h = controlHandles;
      if (h != null) {
        return h;
      }
      profile();
      PosixFdOps.requireNativeProfile();
      String[] logical = {"tcgetpgrp", "tcsetpgrp", "tcflow", "tcflush", "tcsendbreak",
          "tcdrain"};
      java.lang.foreign.FunctionDescriptor idDesc =
          java.lang.foreign.FunctionDescriptor.of(java.lang.foreign.ValueLayout.JAVA_INT,
              java.lang.foreign.ValueLayout.JAVA_INT);
      java.lang.foreign.FunctionDescriptor[] descs = {
        idDesc,
        java.lang.foreign.FunctionDescriptor.of(java.lang.foreign.ValueLayout.JAVA_INT,
            java.lang.foreign.ValueLayout.JAVA_INT, java.lang.foreign.ValueLayout.JAVA_INT),
        java.lang.foreign.FunctionDescriptor.of(java.lang.foreign.ValueLayout.JAVA_INT,
            java.lang.foreign.ValueLayout.JAVA_INT, java.lang.foreign.ValueLayout.JAVA_INT),
        java.lang.foreign.FunctionDescriptor.of(java.lang.foreign.ValueLayout.JAVA_INT,
            java.lang.foreign.ValueLayout.JAVA_INT, java.lang.foreign.ValueLayout.JAVA_INT),
        java.lang.foreign.FunctionDescriptor.of(java.lang.foreign.ValueLayout.JAVA_INT,
            java.lang.foreign.ValueLayout.JAVA_INT, java.lang.foreign.ValueLayout.JAVA_INT),
        idDesc,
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
      controlHandles = h;
      return h;
    }
  }

  private static java.lang.invoke.MethodHandle controlOp(int index, String facade) {
    java.lang.invoke.MethodHandle h = controlHandles()[index];
    if (h == null) {
      throw new IllegalStateException(
          "REFUSED: PosixTerminalControlOps." + facade + " has no libc " + facade
              + " binding on this JVM");
    }
    return h;
  }

  /** True when every family symbol is bound on this JVM. */
  public static boolean allBound() {
    java.lang.invoke.MethodHandle[] h = controlHandles();
    for (java.lang.invoke.MethodHandle handle : h) {
      if (handle == null) {
        return false;
      }
    }
    return true;
  }

  /** Publish the captured errno (EINVAL when empty) and answer the kernel -1. */
  private static int publishCaptured(java.lang.foreign.MemorySegment state) {
    int captured = state.get(java.lang.foreign.ValueLayout.JAVA_INT, 0L);
    DeviceErrno.set(captured != 0 ? captured : DeviceErrno.EINVAL);
    return -1;
  }

  /**
   * {@code pid_t tcgetpgrp(int fd)}: the foreground process-group
   * id of the terminal named by {@code fd}. Returns the id on
   * success (errno cell preserved) or -1 with the captured errno
   * published to {@link DeviceErrno} (EBADF for a bad fd, ENOTTY
   * when {@code fd} is not a controlling terminal) exactly like C.
   */
  public static int tcgetpgrp(int fd) {
    try (var arena = java.lang.foreign.Arena.ofConfined()) {
      java.lang.foreign.MemorySegment state = arena.allocate(CAPTURE_LAYOUT);
      int rc = (int) controlOp(ID_TCGETPGRP, "tcgetpgrp").invokeExact(state, fd);
      return rc < 0 ? publishCaptured(state) : rc;
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      DeviceErrno.set(DeviceErrno.EINTR);
      return -1;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable e) {
      throw new IllegalStateException(
          "REFUSED: PosixTerminalControlOps.tcgetpgrp downcall failed: " + e, e);
    }
  }

  /**
   * {@code int tcsetpgrp(int fd, pid_t pgrp)}: set the foreground
   * process-group id of the terminal named by {@code fd} to
   * {@code pgrp}. Returns 0 on success (errno cell preserved) or
   * -1 with the captured errno published (EBADF/ENOTTY/EINVAL/
   * EPERM are the kernel's to judge), exactly like C.
   */
  public static int tcsetpgrp(int fd, int pgrp) {
    return call2(ID_TCSETPGRP, "tcsetpgrp", fd, pgrp);
  }

  /**
   * {@code int tcflow(int fd, int action)}: suspend or resume
   * output/input flow on {@code fd} per {@code action}
   * (TCOOFF/TCOON/TCIOFF/TCION). Returns 0 on success (errno cell
   * preserved) or -1 with the captured errno published, like C.
   */
  public static int tcflow(int fd, int action) {
    return call2(ID_TCFLOW, "tcflow", fd, action);
  }

  /**
   * {@code int tcflush(int fd, int queue)}: discard pending input
   * and/or output on {@code fd} per {@code queue}
   * (TCIFLUSH/TCOFLUSH/TCIOFLUSH). Returns 0 on success (errno
   * cell preserved) or -1 with the captured errno published, like C.
   */
  public static int tcflush(int fd, int queue) {
    return call2(ID_TCFLUSH, "tcflush", fd, queue);
  }

  /**
   * {@code int tcsendbreak(int fd, int duration)}: transmit a
   * break (zero-valued bits) on {@code fd} for at least
   * {@code duration} zero bits ({@code duration} 0 rides the
   * implementation-defined break length). Returns 0 on success
   * (errno cell preserved) or -1 with the captured errno published,
   * exactly like C.
   */
  public static int tcsendbreak(int fd, int duration) {
    return call2(ID_TCSENDBREAK, "tcsendbreak", fd, duration);
  }

  /**
   * {@code int tcdrain(int fd)}: block until all output written to
   * {@code fd} has been transmitted. Returns 0 on success (errno
   * cell preserved) or -1 with the captured errno published
   * (EBADF for a bad fd, ENOTTY when {@code fd} is not a terminal),
   * exactly like C. This is the synchronous worker leg only; the
   * pinned {@code capi safe} spelling queues on the safe-io lane
   * in {@link SafeIoOps#tcdrainSafe} and never calls here inline.
   */
  public static int tcdrain(int fd) {
    return call1(ID_TCDRAIN, "tcdrain", fd);
  }

  /** Shared one-int leg: 0 on success, -1 with errno published on failure. */
  private static int call1(int index, String facade, int a) {
    try (var arena = java.lang.foreign.Arena.ofConfined()) {
      java.lang.foreign.MemorySegment state = arena.allocate(CAPTURE_LAYOUT);
      int rc = (int) controlOp(index, facade).invokeExact(state, a);
      return rc < 0 ? publishCaptured(state) : rc;
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      DeviceErrno.set(DeviceErrno.EINTR);
      return -1;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable e) {
      throw new IllegalStateException(
          "REFUSED: PosixTerminalControlOps." + facade + " downcall failed: " + e, e);
    }
  }

  /** Shared two-int leg: 0 on success, -1 with errno published on failure. */
  private static int call2(int index, String facade, int a, int b) {
    try (var arena = java.lang.foreign.Arena.ofConfined()) {
      java.lang.foreign.MemorySegment state = arena.allocate(CAPTURE_LAYOUT);
      int rc = (int) controlOp(index, facade).invokeExact(state, a, b);
      return rc < 0 ? publishCaptured(state) : rc;
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      DeviceErrno.set(DeviceErrno.EINTR);
      return -1;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable e) {
      throw new IllegalStateException(
          "REFUSED: PosixTerminalControlOps." + facade + " downcall failed: " + e, e);
    }
  }
}
