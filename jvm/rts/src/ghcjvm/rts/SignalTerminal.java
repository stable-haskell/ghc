// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.Arena;
import java.lang.foreign.FunctionDescriptor;
import java.lang.foreign.Linker;
import java.lang.foreign.MemoryLayout;
import java.lang.foreign.MemorySegment;
import java.lang.foreign.StructLayout;
import java.lang.foreign.SymbolLookup;
import java.lang.foreign.ValueLayout;
import java.lang.invoke.MethodHandle;

/**
 * The native signal-terminal half of the Goal 0028 exit path: reset one
 * signal to its default disposition, unblock it, and re-raise it against
 * our own pid so the process dies BY the signal (never by {@code exit}).
 *
 * <p>Frozen contract (pinned {@code RtsStartup.c:879-903} order, no new C):
 * {@link #exitBySignal} validates the signal number, requires the existing
 * native signal+term selection, then (1) resets the disposition via {@code
 * PosixSignalOps.install(sig, STG_SIG_DFL)} (NOT {@code
 * restoreDisposition}, which would restore the OLD handler; {@code install}
 * works after ingress detach); (2) allocates a fresh {@code sigset_t} via
 * {@code new NativeSegment(PosixTermOps.sigsetBytes())} in
 * try-with-resources and runs {@code sigemptyset}, {@code sigaddset(sig)},
 * {@code sigprocmask(SIG_UNBLOCK, set, Addr.nullAddr())} without restoring
 * the terminal mask; (3) returns 255 WITHOUT kill for the stop/continue
 * exclusions; (4) otherwise sends the signal to our own positive {@code
 * getpid} result via JDK public FFM libc {@code getpid()->JAVA_INT} and
 * {@code kill(JAVA_INT, JAVA_INT)->JAVA_INT}, then returns 255 if still
 * alive. The ONLY return value is 255, and only when the process is still
 * alive after the terminal action. Never {@code System.exit} inside.
 *
 * <p>Error policy: reset/unblock syscall error RETURNS are ignored exactly
 * as native does (resetting {@code SIGKILL} fails with {@code EINVAL} but
 * the kill MUST still occur). Missing FFM bindings, profile selection, or
 * setup is an explicit loud {@code IllegalStateException} naming the gap,
 * never a silent native fallback. Thrown refusals from the sibling signal
 * lane (missing setup) propagate; only returned error codes are ignored.
 *
 * <p>Stop/continue exclusions (platform-gated on {@link
 * PosixTermOps#layoutName}, the existing gate): Darwin 17/18/21/22/19
 * ({@code SIGSTOP/SIGTSTP/SIGTTIN/SIGTTOU/SIGCONT}, SDK-verified: host
 * check reads 17/18/21/22/19 with {@code NSIG=32}, matching the task pin)
 * and Linux 19/20/21/22/18 ({@code SIGSTOP/SIGTSTP/SIGTTIN/SIGTTOU/SIGCONT}
 * per {@code asm-generic/signal.h}, task-pinned). {@code SIG_UNBLOCK} is 2
 * on Darwin and 1 on Linux (the middle value between the {@link
 * PosixTermOps} pinned {@code SIG_BLOCK} 1/0 and {@code SIG_SETMASK} 3/2).
 * Valid signals are 1..31 on Darwin ({@code NSIG=32}) and 1..64 on Linux
 * ({@code _NSIG=65}); non-positive and unknown numbers are REFUSED before
 * any setup is touched (libc must not be relied on to reject: Darwin
 * {@code sigaddset(0)} and {@code sigaddset(32)} silently succeed).
 *
 * <p>The reset code is the sibling-owned {@link
 * SignalHandlerStore#STG_SIG_DFL} (-1, pinned GHC {@code
 * rts/include/rts/Signals.h:20}), called directly: the sibling lane is
 * committed in this tree, so no reflective seam remains. An unselected
 * signal lane refuses loudly naming the prerequisite.
 *
 * <p>Confinement: this class stays package-private and Loader-UNLISTED
 * (no {@link Loader} row). {@code Main} alone calls it at the outer CLI
 * boundary; the Haskell shutdown half before the terminal action is
 * integrator-owned ({@code Main}/{@code RuntimeExitControl}). Lifetimes
 * stay process-owned: the only native storage is the fresh method-local
 * sigset segment, closed before return; no guest closure, ByteArray, Pin,
 * or stable reference is created, retained, or reachable from here.
 */
final class SignalTerminal {
  private SignalTerminal() {}

  /** The only return value: the process survived the terminal action. */
  private static final int STILL_ALIVE = 255;

  /**
   * This JVM's platform key under the existing gate ({@code darwin64},
   * {@code linux-x86_64}, {@code linux-aarch64}); unknown platforms
   * refuse from inside {@link PosixTermOps#layoutName}. Package-private
   * for the same-package check.
   */
  static String platform() {
    return PosixTermOps.layoutName();
  }

  private static boolean isDarwin() {
    return platform().equals("darwin64");
  }

  /**
   * The pinned {@code SIG_UNBLOCK} how value: 2 on Darwin, 1 on Linux.
   * Package-private for the same-package check.
   */
  static int sigUnblock() {
    return isDarwin() ? 2 : 1;
  }

  /**
   * Largest valid signal number: 31 on Darwin ({@code NSIG=32}), 64 on
   * Linux ({@code _NSIG=65}). Package-private for the same-package check.
   */
  static int maxSignal() {
    return isDarwin() ? 31 : 64;
  }

  /**
   * Pure stop/continue exclusion classifier (no FFM, no selection): true
   * for Darwin 17/18/21/22/19 and Linux 19/20/21/22/18. Out-of-range
   * inputs simply classify false here; {@link #exitBySignal} validates
   * the range separately. Package-private for the same-package check.
   */
  static boolean isTerminalExclusion(int sig) {
    if (isDarwin()) {
      return sig == 17 || sig == 18 || sig == 21 || sig == 22 || sig == 19;
    }
    return sig == 19 || sig == 20 || sig == 21 || sig == 22 || sig == 18;
  }

  /**
   * The terminal action: reset {@code sig} to default, unblock it, and
   * re-raise it against our own pid. Returns 255 if (and only if) the
   * process is still alive afterwards: the stop/continue exclusions
   * return 255 without kill, and any surviving kill path falls through
   * to 255. Package-private: {@code Main} alone calls this at the outer
   * CLI boundary; guest bytecode never reaches it (Loader-UNLISTED).
   *
   * @throws IllegalStateException with a {@code REFUSED} gap on a bad
   *     signal number or any missing binding, profile, or setup
   */
  static int exitBySignal(int sig) {
    if (sig < 1) {
      throw new IllegalStateException(
          "REFUSED: SignalTerminal needs a positive signal number, have " + sig);
    }
    int max = maxSignal();
    if (sig > max) {
      throw new IllegalStateException(
          "REFUSED: SignalTerminal has no signal " + sig + " on " + platform()
              + " (valid 1.." + max + ")");
    }
    if (!PosixTermOps.isNativeProfile()) {
      throw new IllegalStateException(
          "REFUSED: SignalTerminal requires the existing PosixTermOps native"
              + " profile; pure profile has no sigset/sigprocmask binding");
    }
    // (1) Reset to default. The sibling's returned error code is ignored
    // as native does (SIGKILL reset fails; the kill still occurs); a
    // thrown refusal (missing signal setup) propagates.
    resetToDefault(sig);
    // (2) Unblock exactly this signal through a fresh method-local set.
    // Error returns ignored as native does; the terminal mask is NOT
    // restored (this is the exit path).
    try (NativeSegment set = new NativeSegment(PosixTermOps.sigsetBytes())) {
      Addr s = set.addr(0);
      PosixTermOps.sigemptyset(s);
      PosixTermOps.sigaddset(s, sig);
      PosixTermOps.sigprocmask(sigUnblock(), s, Addr.nullAddr());
    }
    // (3) Stop/continue exclusions die by exit status, never by delivery.
    if (isTerminalExclusion(sig)) {
      return STILL_ALIVE;
    }
    // (4) Re-raise against our own pid; reaching the return means alive.
    int pid = ownPid();
    if (pid <= 0) {
      // Never pass 0 (own process group) or a negative pid (group/all)
      // to kill: a non-positive getpid result fails closed instead.
      throw new IllegalStateException(
          "REFUSED: SignalTerminal got non-positive getpid result " + pid
              + "; refusing to kill outside our own pid");
    }
    killOwn(pid, sig);
    return STILL_ALIVE;
  }

  /**
   * Step (1): direct {@code PosixSignalOps.install(sig, STG_SIG_DFL)}.
   * The sibling observer is consulted first so an unselected signal
   * lane refuses naming the prerequisite; the install result itself is
   * ignored (native ignores reset error returns; thrown refusals for
   * missing setup propagate).
   */
  private static void resetToDefault(int sig) {
    if (!PosixSignalOps.isNativeProfile()) {
      throw new IllegalStateException(
          "REFUSED: SignalTerminal requires the existing native signal"
              + " profile; PosixSignalOps reports its lane unselected");
    }
    PosixSignalOps.install(sig, SignalHandlerStore.STG_SIG_DFL);
  }

  // ---- Own getpid/kill binding (NativeMath discipline) ----

  private static final int GETPID = 0;
  private static final int KILL = 1;

  /** Capture-state layout and errno member offset (pure layout, no binding). */
  private static final StructLayout CAPTURE_LAYOUT = Linker.Option.captureStateLayout();

  private static final long ERRNO_OFF =
      CAPTURE_LAYOUT.byteOffset(MemoryLayout.PathElement.groupElement("errno"));

  /** All-or-nothing native binding: downcalls for getpid and kill. */
  private static final class Binding {
    final MethodHandle[] handles;

    Binding(MethodHandle[] handles) {
      this.handles = handles;
    }
  }

  private static final Object SELECT_LOCK = new Object();

  /** Null until {@link #selectNativeProfile} succeeds; never cleared. */
  private static volatile Binding nativeBinding;

  /**
   * True once {@link #selectNativeProfile} has succeeded. Never unsets.
   * Package-private: observes, never binds.
   */
  static boolean isNativeProfile() {
    return nativeBinding != null;
  }

  /**
   * Fail-closed native-access gate, before any library load is attempted.
   * Package-private.
   */
  static void requireNativeAccess() {
    if (!SignalTerminal.class.getModule().isNativeAccessEnabled()) {
      throw new IllegalStateException(
          "REFUSED: SignalTerminal requires JVM native access for this module"
              + " (--enable-native-access=ALL-UNNAMED); refusing to bind libc"
              + " without the grant");
    }
  }

  /**
   * One-way, idempotent native-profile selection for the getpid/kill
   * pair. Requires the EXISTING {@link PosixTermOps} native selection
   * first and reuses its proven bound provider (no duplicated provider
   * list, no second-guess of libc placement); both symbols must resolve
   * or selection throws leaving the pure profile in force.
   * Package-private: startup wiring and the same-package check only.
   */
  static void selectNativeProfile() {
    if (nativeBinding != null) {
      return;
    }
    synchronized (SELECT_LOCK) {
      if (nativeBinding != null) {
        return;
      }
      requireNativeAccess();
      if (!PosixTermOps.isNativeProfile()) {
        throw new IllegalStateException(
            "REFUSED: SignalTerminal native-profile selection requires the"
                + " existing PosixTermOps native selection first; refusing to"
                + " bind getpid/kill without the proven term provider");
      }
      nativeBinding = bind(PosixTermOps.boundLibrary());
    }
  }

  // The restricted calls below (explicit library lookup + downcall links
  // with errno capture) are the entire native surface of this seam; the
  // suppression is scoped to this method only, and the JVM still requires
  // --enable-native-access at run time.
  @SuppressWarnings("restricted")
  private static Binding bind(String provider) {
    final SymbolLookup lookup;
    try {
      lookup = SymbolLookup.libraryLookup(provider, Arena.global());
    } catch (IllegalCallerException e) {
      throw new IllegalStateException(
          "REFUSED: SignalTerminal native-profile selection denied: JVM native"
              + " access is not enabled for this module: "
              + e,
          e);
    }
    Linker linker = Linker.nativeLinker();
    String[] names = {"getpid", "kill"};
    FunctionDescriptor[] descriptors = {
      FunctionDescriptor.of(ValueLayout.JAVA_INT),
      FunctionDescriptor.of(
          ValueLayout.JAVA_INT, ValueLayout.JAVA_INT, ValueLayout.JAVA_INT),
    };
    MethodHandle[] handles = new MethodHandle[names.length];
    for (int i = 0; i < names.length; i++) {
      final MemorySegment symbol = lookup.find(names[i]).orElse(null);
      if (symbol == null) {
        throw new IllegalStateException(
            "SignalTerminal native-profile selection failed: provider " + provider
                + " is missing symbol "
                + names[i]);
      }
      try {
        handles[i] =
            linker.downcallHandle(
                symbol, descriptors[i], Linker.Option.captureCallState("errno"));
      } catch (IllegalCallerException e) {
        throw new IllegalStateException(
            "REFUSED: SignalTerminal native-profile selection denied while linking "
                + names[i]
                + ": "
                + e,
            e);
      }
    }
    return new Binding(handles);
  }

  private static MethodHandle handle(int index, String facade) {
    Binding binding = nativeBinding;
    if (binding == null) {
      throw new IllegalStateException(
          "REFUSED: SignalTerminal " + facade + " requires the native profile;"
              + " pure profile has no getpid/kill binding");
    }
    return binding.handles[index];
  }

  private static IllegalStateException failed(String symbol, Throwable cause) {
    return new IllegalStateException(
        "SignalTerminal downcall failed: " + symbol + ": " + cause, cause);
  }

  /** Our own pid via libc getpid (house errno discipline: set only on -1). */
  private static int ownPid() {
    MethodHandle h = handle(GETPID, "getpid");
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment state = arena.allocate(CAPTURE_LAYOUT);
      try {
        int pid = (int) h.invokeExact(state);
        if (pid == -1) {
          DeviceErrno.set(state.get(ValueLayout.JAVA_INT, ERRNO_OFF));
        }
        return pid;
      } catch (Throwable t) {
        throw failed("getpid", t);
      }
    }
  }

  /**
   * Step (4) delivery: {@code kill(pid, sig)}. The error return is
   * ignored (a surviving process reports 255 either way); the {@link
   * DeviceErrno} cell follows the house discipline (set from the capture
   * exactly on -1, else preserved).
   */
  private static void killOwn(int pid, int sig) {
    MethodHandle h = handle(KILL, "kill");
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment state = arena.allocate(CAPTURE_LAYOUT);
      try {
        int rc = (int) h.invokeExact(state, pid, sig);
        if (rc == -1) {
          DeviceErrno.set(state.get(ValueLayout.JAVA_INT, ERRNO_OFF));
        }
      } catch (Throwable t) {
        throw failed("kill", t);
      }
    }
  }
}
