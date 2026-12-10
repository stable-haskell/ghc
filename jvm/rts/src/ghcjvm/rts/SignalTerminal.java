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
 * {@link #exitBySignal} requires the existing native signal+term
 * selection, then (1) resets the disposition via {@code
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
 * <p>Signal domain: ANY {@code int} is accepted; there is deliberately no
 * up-front range gate. Bad numbers flow through the pinned order exactly
 * as native does: the reset reports {@code STG_SIG_ERR}, {@code sigaddset}
 * fails (libc must not be relied on to reject — Darwin {@code
 * sigaddset(0)} and {@code sigaddset(32)} silently succeed — but every
 * outcome is ignored either way), {@code kill} fails {@code EINVAL}, and
 * the survivor return is 255. Signal 0 performs its specified existence
 * check without delivering anything, so it likewise reports 255. Signal
 * 0 and out-of-range numbers therefore report {@code ALIVE rc=255},
 * never a refusal. No native equivalence beyond the check's owned-child
 * raise legs is claimed here.
 *
 * <p>Error policy — LOUD setup refusals versus IGNORED syscall error
 * returns. The two classes are disjoint by construction:
 * <ul>
 *   <li>LOUD {@code IllegalStateException} ({@code REFUSED}) iff the
 *   terminal action cannot be SET UP: the term native profile is
 *   unselected, the signal native profile is unselected (thrown by the
 *   sibling out of {@code install} before any C call), the getpid/kill
 *   binding is missing on a kill path (the exclusion paths return
 *   before the binding is touched and never need it), or {@code getpid}
 *   returned a non-positive pid (fail-closed: never {@code kill} a
 *   group or the world).</li>
 *   <li>IGNORED error RETURNS from issued syscalls: the {@code install}
 *   {@code STG_SIG_ERR} (unsettable {@code SIGKILL}/{@code SIGSTOP} as
 *   well as bad signo), the {@code sigemptyset}/{@code sigaddset}/{@code
 *   sigprocmask} nonzero returns, and the {@code kill} {@code -1}
 *   (including {@code EINVAL} for bad signo). Exactly as native, the
 *   kill is STILL attempted after reset/unblock failures, and 255 is
 *   returned iff the process is still alive. The {@link DeviceErrno}
 *   cell follows the house discipline (set from the errno capture
 *   exactly on {@code -1}, else preserved).</li>
 * </ul>
 *
 * <p>Stop/continue exclusions (platform-gated on {@link
 * PosixTermOps#layoutName}, the existing gate): Darwin 17/18/21/22/19
 * ({@code SIGSTOP/SIGTSTP/SIGTTIN/SIGTTOU/SIGCONT}, SDK-verified: host
 * check reads 17/18/21/22/19 with {@code NSIG=32}, matching the task pin)
 * and Linux 19/20/21/22/18 ({@code SIGSTOP/SIGTSTP/SIGTTIN/SIGTTOU/SIGCONT}
 * per {@code asm-generic/signal.h}, task-pinned). {@code SIG_UNBLOCK} is 2
 * on Darwin and 1 on Linux (the middle value between the {@link
 * PosixTermOps} pinned {@code SIG_BLOCK} 1/0 and {@code SIG_SETMASK} 3/2).
 * The documented valid ranges are 1..31 on Darwin ({@code NSIG=32}) and
 * 1..64 on Linux ({@code _NSIG=65}); see {@link #maxSignal}. They are
 * informational only and are NOT enforced here.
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
   * Largest documented signal number: 31 on Darwin ({@code NSIG=32}), 64
   * on Linux ({@code _NSIG=65}). Informational platform bound for checks
   * and boundary documentation; {@link #exitBySignal} does NOT enforce
   * it (any int flows through; bad numbers die by ignored error returns
   * and report 255). Package-private for the same-package check.
   */
  static int maxSignal() {
    return isDarwin() ? 31 : 64;
  }

  /**
   * Pure stop/continue exclusion classifier (no FFM, no selection): true
   * for Darwin 17/18/21/22/19 and Linux 19/20/21/22/18. Out-of-range
   * inputs simply classify false here; {@link #exitBySignal} accepts any
   * int and only these listed numbers take the no-kill path.
   * Package-private for the same-package check.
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
   * to 255. Any int {@code sig} is accepted (signal 0 and out-of-range
   * numbers flow through ignored error returns to 255). Package-private:
   * {@code Main} alone calls this at the outer CLI boundary; guest
   * bytecode never reaches it (Loader-UNLISTED).
   *
   * @throws IllegalStateException with a {@code REFUSED} gap on any
   *     missing binding, profile, or setup (bad signal numbers are NOT
   *     refused: they flow through and report 255)
   */
  static int exitBySignal(int sig) {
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

  /** Frozen getpid/kill symbols in dispatch order. */
  private static final String[] NAMES = {"getpid", "kill"};

  /** Downcall descriptors in dispatch order. */
  private static final FunctionDescriptor[] DESCRIPTORS = {
    FunctionDescriptor.of(ValueLayout.JAVA_INT),
    FunctionDescriptor.of(
        ValueLayout.JAVA_INT, ValueLayout.JAVA_INT, ValueLayout.JAVA_INT),
  };

  /**
   * Wave 33H lazy native binding: resolved getpid/kill addresses.
   * Startup selection resolves both symbols eagerly (fail-closed);
   * the two {@code downcallHandle} adapters link on first use.
   */
  private static final class Binding {
    final MemorySegment[] addresses;
    volatile MethodHandle[] handles;
    final Object handleLock = new Object();

    Binding(MemorySegment[] addresses) {
      this.addresses = addresses;
      this.handles = new MethodHandle[NAMES.length];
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

  // The restricted call below (explicit library lookup with errno
  // capture) is part of the native surface of this seam; the downcall
  // links moved to linkHandle (lazy, on first use). The suppression is
  // scoped to these methods only, and the JVM still requires
  // --enable-native-access at run time.
  //
  // <p>Startup contract: both symbols must resolve here, eagerly, or
  // selection throws leaving the pure profile in force (fail-closed
  // exit 5 upstream). Only the downcallHandle adapter construction is
  // deferred.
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
    MemorySegment[] addresses = new MemorySegment[NAMES.length];
    for (int i = 0; i < NAMES.length; i++) {
      final MemorySegment symbol = lookup.find(NAMES[i]).orElse(null);
      if (symbol == null) {
        throw new IllegalStateException(
            "SignalTerminal native-profile selection failed: provider " + provider
                + " is missing symbol "
                + NAMES[i]);
      }
      addresses[i] = symbol;
    }
    return new Binding(addresses);
  }

  /** Lazily links (and memoizes) one downcall adapter; thread-safe per lane. */
  @SuppressWarnings("restricted")
  private static MethodHandle linkHandle(Binding binding, int index) {
    try {
      return Linker.nativeLinker()
          .downcallHandle(
              binding.addresses[index],
              DESCRIPTORS[index],
              Linker.Option.captureCallState("errno"));
    } catch (IllegalCallerException e) {
      throw new IllegalStateException(
          "REFUSED: SignalTerminal native-profile selection denied while linking "
              + NAMES[index]
              + ": "
              + e,
          e);
    }
  }

  private static MethodHandle handle(int index, String facade) {
    Binding binding = nativeBinding;
    if (binding == null) {
      throw new IllegalStateException(
          "REFUSED: SignalTerminal " + facade + " requires the native profile;"
              + " pure profile has no getpid/kill binding");
    }
    MethodHandle h = binding.handles[index];
    if (h != null) {
      return h;
    }
    synchronized (binding.handleLock) {
      h = binding.handles[index];
      if (h == null) {
        h = linkHandle(binding, index);
        MethodHandle[] next = binding.handles.clone();
        next[index] = h;
        binding.handles = next;
      }
      return h;
    }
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
    killPid(pid, sig);
  }

  /**
   * Foreign {@code kill(pid, sig)} leg for {@code c_kill} (w271-s3e):
   * the kernel rc verbatim (0 or -1); the {@link DeviceErrno} cell is
   * set from the capture exactly on -1 and preserved otherwise, so
   * {@code throwErrnoIfMinus1_} in Haskell observes the real errno.
   * Package-private: {@link PosixPidOps} is the only caller.
   */
  static int killPid(int pid, int sig) {
    MethodHandle h = handle(KILL, "kill");
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment state = arena.allocate(CAPTURE_LAYOUT);
      try {
        int rc = (int) h.invokeExact(state, pid, sig);
        if (rc == -1) {
          DeviceErrno.set(state.get(ValueLayout.JAVA_INT, ERRNO_OFF));
        }
        return rc;
      } catch (Throwable t) {
        throw failed("kill", t);
      }
    }
  }
}
