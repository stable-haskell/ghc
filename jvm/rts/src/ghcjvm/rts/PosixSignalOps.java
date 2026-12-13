// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.Arena;
import java.lang.foreign.FunctionDescriptor;
import java.lang.foreign.Linker;
import java.lang.foreign.MemoryLayout;
import java.lang.foreign.MemorySegment;
import java.lang.foreign.SymbolLookup;
import java.lang.foreign.ValueLayout;
import java.lang.invoke.MethodHandle;

/**
 * Ordinary-C self-pipe + disposition helper for the signal facility (Goal 0028).
 *
 * <p>Frozen API v1: {@link #install}, {@link #pipeReadFd}, {@link #close}.
 * The logical table half is {@link SignalHandlerStore}. All native contact
 * is ordinary C ABI through the public pinned JDK Foreign Function &amp;
 * Memory API (ADR 0005 decision line; no exception ADR needed): no JNI, no
 * {@code Unsafe}, no private JVM APIs, no generated native code, and no FFM
 * Java upcall anywhere near the async handler. Binding discipline follows
 * {@link PosixFdOps}: explicit {@code libraryLookup} against frozen
 * absolute paths only, a fail-closed native-access gate, one-way idempotent
 * profile selection, and downcalls with errno capture (plus {@code
 * firstVariadicArg} for the one variadic call, {@code fcntl}).
 *
 * <p>Split of duties: the hand-authored C library ({@code
 * jvm/rts/native/posix_signal.c}) owns every POSIX signal struct ({@code
 * struct sigaction}, {@code sigset_t}), the install/uninstall/describe
 * entry points, and the async trampoline. This class owns the frozen API,
 * the pipe lifecycle (plain-fd libc calls only: {@code pipe}, {@code
 * fcntl}, {@code close}), and the FFM bindings. No {@code struct
 * sigaction} layout appears on the Java side at all — observation crosses
 * as classified ints and opaque byte bitmaps ({@link #describe}, {@link
 * #maskSnapshot}).
 *
 * <p>FACT (pinned native, {@code rts/posix/Signals.c} @ {@code 2c2ebfa8}):
 * {@code stg_sig_install(sig, spi, mask)} blocks the signal, grows the
 * logical table ({@code STG_SIG_DFL} fill), and installs: {@code SIG_IGN}
 * for {@code STG_SIG_IGN}, {@code SIG_DFL} for {@code STG_SIG_DFL}, or the
 * C {@code generic_handler} with {@code SA_SIGINFO} (plus {@code
 * SA_RESETHAND} for {@code STG_SIG_RST}) for handler SPIs; the mask is
 * empty when the mask argument is {@code NULL}; {@code SA_RESTART} is never
 * set. It records the SPI only after a successful {@code sigaction} and
 * returns the prior logical SPI ({@code STG_SIG_ERR} on failure, without
 * recording). The pinned observed site is
 * {@code stg_sig_install(SIGINT=2, STG_SIG_RST=-5, NULL)}: one-shot
 * {@code SA_RESETHAND|SA_SIGINFO} handler, empty mask, no {@code
 * SA_RESTART}; prior logical SPI returned; a second SIGINT observes OS
 * default. The threaded-RTS handler body is an async-safe pipe write only
 * (a full pipe reports {@code EAGAIN} loudly as a lost signal, never
 * silently).
 *
 * <p>The C library implements that shape via {@code posi_install_with_nocldstop}
 * blocks, builds the action (empty mask, no {@code SA_RESTART}, sampling
 * {@code nocldstop} for the next {@code SIGCHLD} install), installs, restores the
 * mask, and reports {@code 0}/{@code -1} (plus the installed-but-failed
 * code when the disposition is installed but the mask restore fails).
 * {@link #install} records the SPI in {@link SignalHandlerStore} after the
 * C call succeeds — and also on the installed-but-restore-failed outcome,
 * which still returns {@code STG_SIG_ERR} (pinned native order) — and
 * returns the prior (or {@code STG_SIG_ERR}, with the loud reason in {@link
 * #lastInstallError}). HAN/RST installs auto-open the pipe so the async
 * writer always has a valid write end; a pipe-open failure inside {@link
 * #install} returns {@code STG_SIG_ERR} (never a quiet success). OBSERVED
 * Darwin: sigaction-get reports an armed RST install as {@code SA_SIGINFO}
 * only (XNU synthesizes get-flags without {@code SA_RESETHAND} while the
 * set path arms one-shot delivery); one-shot arming is delivery-proven
 * only (integration phase, owned children).
 *
 * <p>Trampoline body (C, async-signal-safe only): load the published
 * write-end fd; when nonnegative, a single nonblocking {@code write(2)} of
 * the signo byte with {@code errno} saved and restored; {@code EAGAIN}
 * and other write failures increment lock-free counters ({@link
 * #lostEagain}, {@link #lostError}) instead of touching stdio. No Java, no
 * upcall, no {@code NioWait.signal} (monitor + allocation + NIO — none
 * async-signal-safe), no allocation, no monitor operation.
 *
 * <p>PROCESS-LIFETIME lifecycle (adopted): one pipe, one library, fixed
 * 2 fds, created lazily by {@link #pipeReadFd} (and the in-package {@link
 * #pipeWriteFd}) and by HAN/RST {@link #install}. The write end is {@code
 * O_NONBLOCK} (verified by reading the flags back: a missing bit fails
 * closed loudly); the read end stays blocking, matching the native
 * timer-manager control pipe whose writer handles {@code EAGAIN}. There is
 * NO fd replacement, NO native close/unload, and NO reopen after any
 * handler publication: the pipe and the library stay alive until the owned
 * JVM exits (one program per JVM). Only failed prepublication init may
 * clean up (a just-created pipe whose {@code O_NONBLOCK} setup failed is
 * closed before any handler could reference it — publication implies an
 * open pipe, so creation failure is provably prepublication). DFL/IGN/HAN/
 * RST changes and reinstalls reuse the SAME pipe and remain supported at
 * all times, including after {@link #close}.
 *
 * <p>{@link #close} is TERMINAL idempotent managed-ingress detach, NOT an
 * uninstall: it sets a one-way latch, stops handing out the pipe fds (the
 * accessors refuse after detach), and touches nothing native — no
 * disposition is uninstalled, no fd is closed or invalidated, no library
 * is unloaded. Late handler writes (a delivery preempted across detach,
 * or any post-detach delivery) still occur and are safely ignored precisely
 * because the pipe and the code remain alive: bytes are absorbed by the
 * bounded pipe, or EAGAIN-counted when it is full. Disposition replacement
 * is NOT claimed to quiesce in-flight delivery, here or anywhere — no such
 * proof is pretended. The staged scheduler-owner ingress must tolerate
 * stray bytes. Deferred native-reclamation/reuse qualification is
 * explicitly UNPASSED.
 *
 * <p>Overflow discipline: the {@code O_NONBLOCK} write end reports a full
 * pipe as {@code EAGAIN}, counted loudly ({@link #lostEagain}) with the
 * loss confined to the undelivered byte and {@code errno} preserved. The
 * checks exercise overflow synthetically — never via a delivered signal —
 * by filling the pipe from the write end until {@code EAGAIN} and draining
 * the exact counted bytes back. Async overflow accounting is an
 * integration-phase proof (owned children only).
 *
 * <p>JDK 25 / {@code -Xrs}, RECORDED, not implemented here: HotSpot owns
 * SIGINT on a stock launcher (console handler; Java-level dispatch). A
 * {@code sigaction(SIGINT, ...)} performed after VM init REPLACES the JVM
 * handler with no chaining back to it — the JVM chains only to dispositions
 * predating VM init — so stock-launcher SIGINT ownership would silently move
 * to the program. Under {@code -Xrs} the JVM suppresses its documented
 * OPTIONAL handlers (the console/shutdown-hook signal handling, including
 * SIGINT dispatch) and the program owns those signals fully, matching
 * native RTS expectations; required JVM machinery handlers (SEGV and
 * stack-overflow/crash handling) are NOT suppressed — {@code -Xrs} does
 * not mean "the JVM installs no handlers". The launch-flag choice, and
 * any signal-chaining facility, are integrator/operator-owned. The checks
 * use per-OS scratch signals with
 * exact save/restore and never touch the SIGINT disposition; the pinned
 * {@code stg_sig_install(2,-5,NULL)} call shape is proven on scratch
 * signals, with owned-child SIGINT delivery staged to the integration
 * phase. The scheduler-owner ingress, the runHandlers-table bridge, and
 * the Admission/Codegen row are integrator-staged and are not stubbed here.
 *
 * <p>{@link DeviceErrno} is deliberately untouched: no JSTG lane owns
 * {@code stg_sig_install} yet (the row is integrator-staged), and writing
 * the errno cell without a lane would be untestable speculation. The
 * integrator decides whether the row maps {@code -3} directly or also
 * consults the cell. The pure profile (before {@link #selectNativeProfile})
 * refuses loudly on {@link #install} and {@link #pipeReadFd}; {@link #close}
 * sets the detach latch in every profile (no native contact, so the call
 * is total and identical before and after selection).
 *
 * <p>Ordering (INV-RTS-004): disposition changes, pipe open, and {@link
 * #close} are serialized on one private lock; the lock is held across the
 * store update, so the fixed order is this lock first, then {@link
 * SignalHandlerStore} (which takes no other lock). The C library's async
 * state is lock-free atomics (no lock participates on the delivery path).
 * No other RTS lock participates.
 *
 * <p>FFM notes. {@code fcntl} is variadic: it is linked with {@code
 * firstVariadicArg(2)} in both arities (get/set) — OBSERVED on
 * Darwin/arm64 that a fixed-descriptor downcall delivers garbage for the
 * third argument (junk flags {@code 0x4000c1} read back), while the
 * variadic linkage round-trips exactly (verified against python-fcntl
 * behavior). {@code O_NONBLOCK} is the only remaining Java-side OS pin
 * ({@code 0x4} Darwin FACT from the SDK headers, {@code 04000} Linux
 * RECORDED from POSIX/glibc, anything else refuses); the read-back
 * verification proves the active value on the host.
 *
 * <p>C library resolution, pre-wiring seam: the library path comes from
 * the absolute-path system property {@link #LIB_PROPERTY} (checks pass
 * {@code -Dghcjvm.posi.lib=<abs path>} for the just-built library); unset
 * or unbindable refuses loudly. The staged Make/Nix driver wires the fixed
 * installed path with hash/provenance; the ABI version gate ({@code
 * posi_abi_version() == 1}) fails closed on a wrong library. No C is ever
 * compiled at run time.
 *
 * <p>TARGET-DEFINED divergences from pinned native, both documented: (1)
 * native leaks the transient signal block when {@code sigaction} fails
 * (returns without restoring the mask); the C library restores the mask
 * before every failure return, so no host-process block can leak —
 * verified by mask-unchanged assertions on the {@code -3} paths. (2)
 * Native {@code barf}s (fatal) on a non-SPI value; {@link #install} throws
 * {@code IllegalStateException} ({@code REFUSED}) instead of killing the
 * host JVM.
 */
public final class PosixSignalOps {
  private PosixSignalOps() {}

  /**
   * System property naming the absolute path of the built {@code
   * libposixsignal} shared library (pre-wiring seam; the staged Make/Nix
   * driver wires the fixed installed path with hash/provenance).
   * Package-private: the in-package checks share this single seam.
   */
  static final String LIB_PROPERTY = "ghcjvm.posi.lib";

  /** Expected {@code posi_abi_version()}; anything else fails closed. */
  private static final int POSI_ABI = 1;

  /** Disposition kinds, mirroring {@code POSI_KIND_*} in posix_signal.h. */
  static final int KIND_DFL = 0;
  static final int KIND_IGN = 1;
  static final int KIND_TRAMP = 2;
  static final int KIND_OTHER = 3;

  /**
   * Installed-but-restore-failed install outcome, mirroring {@code
   * POSI_INSTALLED_RESTORE_FAILED} in posix_signal.h. Outside the
   * {@code -1..-5} SPI vocabulary: unmistakable in every domain.
   */
  static final int INSTALLED_RESTORE_FAILED = -6;

  /**
   * Frozen libc candidates, delegated to {@link PosixLibcLookup#frozenLibcCandidates}
   * (OS-aware: Darwin libSystem alone; Linux frozen {@code libc.so.6} rows).
   * Selection itself goes through {@link PosixLibcLookup#candidates} (nix fallback
   * on Linux applies there too). See Note [W294 OS-Aware Libc Libm Lookup].
   */
  static final String[] LIBRARY_CANDIDATES = PosixLibcLookup.frozenLibcCandidates();

  /** {@code fcntl} commands, 3/4 on every profile (POSIX). */
  private static final int F_GETFL = 3;
  private static final int F_SETFL = 4;

  /** Frozen libc symbols. */
  private static final String[] LIBC_NAMES = {"pipe", "fcntl", "close", "raise"};

  private static final int LIBC_PIPE = 0;
  private static final int LIBC_FCNTL = 1;
  private static final int LIBC_CLOSE = 2;
  private static final int LIBC_RAISE = 3;

  /** Frozen libposixsignal symbols, dispatch order. */
  private static final String[] POSI_NAMES = {
    "posi_abi_version",
    "posi_install_with_nocldstop",
    "posi_restore",
    "posi_describe",
    "posi_mask_snapshot",
    "posi_lost_eagain",
    "posi_lost_error",
  };

  private static final int POSI_ABI_VERSION = 0;
  private static final int POSI_INSTALL = 1;
  private static final int POSI_RESTORE = 2;
  private static final int POSI_DESCRIBE = 3;
  private static final int POSI_MASK_SNAPSHOT = 4;
  private static final int POSI_LOST_EAGAIN = 5;
  private static final int POSI_LOST_ERROR = 6;

  /** Captured-state layout ({@code struct{int errno}}); the state segment leads each call. */
  private static final MemoryLayout ERRNO_LAYOUT = Linker.Option.captureStateLayout();

  /** Downcall descriptors for the lazy libc lanes (pipe, fcntl-get, fcntl-set, close). */
  private static final FunctionDescriptor DESC_PIPE =
      FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.ADDRESS);
  private static final FunctionDescriptor DESC_FCNTL_GET =
      FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.JAVA_INT, ValueLayout.JAVA_INT);
  private static final FunctionDescriptor DESC_FCNTL_SET =
      FunctionDescriptor.of(
          ValueLayout.JAVA_INT, ValueLayout.JAVA_INT, ValueLayout.JAVA_INT, ValueLayout.JAVA_INT);
  private static final FunctionDescriptor DESC_CLOSE =
      FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.JAVA_INT);
  private static final FunctionDescriptor DESC_RAISE =
      FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.JAVA_INT);

  /** Downcall descriptors for the lazy libposixsignal lanes, {@link #POSI_NAMES} order. */
  private static final FunctionDescriptor[] POSI_DESCRIPTORS = posiDescriptors();

  /**
   * B3 I/O hot-path cold outlining: descriptor table construction for the
   * static initializer, so {@code <clinit>} stays under C2 FreqInlineSize.
   * Same table, same order.
   */
  private static FunctionDescriptor[] posiDescriptors() {
    return new FunctionDescriptor[] {
      FunctionDescriptor.of(ValueLayout.JAVA_INT),
      FunctionDescriptor.of(
          ValueLayout.JAVA_INT, ValueLayout.JAVA_INT, ValueLayout.JAVA_INT, ValueLayout.JAVA_INT, ValueLayout.JAVA_INT),
      FunctionDescriptor.of(
          ValueLayout.JAVA_INT, ValueLayout.JAVA_INT, ValueLayout.JAVA_INT, ValueLayout.JAVA_INT),
      FunctionDescriptor.of(
          ValueLayout.JAVA_INT,
          ValueLayout.JAVA_INT,
          ValueLayout.ADDRESS,
          ValueLayout.ADDRESS,
          ValueLayout.ADDRESS),
      FunctionDescriptor.of(
          ValueLayout.JAVA_INT,
          ValueLayout.ADDRESS,
          ValueLayout.JAVA_INT,
          ValueLayout.ADDRESS),
      FunctionDescriptor.of(ValueLayout.JAVA_LONG),
      FunctionDescriptor.of(ValueLayout.JAVA_LONG),
    };
  }

  /**
   * Wave 33H lazy native binding: resolved symbol addresses plus both
   * library paths for provenance. Startup selection ({@link #bind})
   * resolves every frozen symbol eagerly (fail-closed on a missing
   * library or symbol) and links exactly one adapter — {@code
   * posi_abi_version} for the ABI gate; every other {@code
   * downcallHandle} adapter links on first use, so cold launches that
   * never touch signals pay one adapter instead of eleven.
   */
  private static final class Binding {
    final MemorySegment[] libcAddrs;
    final MemorySegment[] posiAddrs;
    volatile MethodHandle hPipe;
    volatile MethodHandle hFcntlGet;
    volatile MethodHandle hFcntlSet;
    volatile MethodHandle hClose;
    volatile MethodHandle hRaise;
    volatile MethodHandle[] posi;
    final Object handleLock = new Object();
    final String libc;
    final String siglo;

    Binding(
        MemorySegment[] libcAddrs,
        MemorySegment[] posiAddrs,
        MethodHandle hAbiVersion,
        String libc,
        String siglo) {
      this.libcAddrs = libcAddrs;
      this.posiAddrs = posiAddrs;
      MethodHandle[] posi = new MethodHandle[POSI_NAMES.length];
      posi[POSI_ABI_VERSION] = hAbiVersion;
      this.posi = posi;
      this.libc = libc;
      this.siglo = siglo;
    }
  }

  private static final Object SELECT_LOCK = new Object();

  /** Null until {@link #selectNativeProfile} succeeds; never cleared. */
  private static volatile Binding nativeBinding;

  /**
   * True once {@link #selectNativeProfile} has succeeded. Never unsets.
   * Package-private: trusted in-package callers only.
   */
  static boolean isNativeProfile() {
    return nativeBinding != null;
  }

  /**
   * The bound library paths ({@code libc | siglo}). Requires the native
   * profile. Package-private: binding provenance for checks and records.
   */
  static String boundLibrary() {
    Binding binding = nativeBinding;
    if (binding == null) {
      throw new IllegalStateException(
          "REFUSED: PosixSignalOps boundLibrary requires the native profile");
    }
    return binding.libc + " | " + binding.siglo;
  }

  /**
   * Fail-closed native-access gate. Package-private: trusted in-package
   * callers only.
   */
  static void requireNativeAccess() {
    if (!PosixSignalOps.class.getModule().isNativeAccessEnabled()) {
      throw new IllegalStateException(
          "REFUSED: PosixSignalOps requires JVM native access for this module"
              + " (--enable-native-access=ALL-UNNAMED); refusing to bind libc"
              + " without the grant");
    }
  }

  /**
   * The only Java-side OS pin: {@code O_NONBLOCK} ({@code 0x4} Darwin FACT,
   * {@code 04000} Linux RECORDED). Anything else refuses. Proved on the
   * host by the read-back verification in the pipe-open path.
   * Package-visible for the D-054 {@code __hscore_o_nonblock} row in
   * {@link MallocOps#invokeForeign}.
   *
   * <p>B3 Posix-IO (See Note [B3 Posix IO Inline Budget] in {@link PosixFdOps}):
   * anchor: the {@code o*} gates stay per-call sysprop reads (the platform
   * pin is recomputed, never cached) with cold shared refusal builders.
   */
  static int oNonblock() {
    String os = System.getProperty("os.name", "");
    if (os.startsWith("Mac")) {
      return 0x4;
    }
    if (os.equals("Linux")) {
      return 04000;
    }
    throw refuseOsFlag(os, "O_NONBLOCK");
  }

  /**
   * B3 I/O hot-path cold outlining: shared cold unknown-OS refusal
   * constructor for the {@code o*} gates, so the gates carry zero string
   * concatenation. Same messages as the inline throws they replace.
   */
  private static IllegalStateException refuseOsFlag(String os, String flag) {
    return new IllegalStateException(
        "REFUSED: PosixSignalOps unknown os.name '" + os + "': no " + flag + " pinned");
  }

  /**
   * D-077: OS-pinned open flags (Darwin FACT / Linux RECORDED), same gate
   * shape as {@link #oNonblock}. Package-visible for the {@code
   * __hscore_o_append/creat/trunc/excl/noctty} rows in {@link
   * MallocOps#invokeForeign}.
   */
  static int oAppend() {
    String os = System.getProperty("os.name", "");
    if (os.startsWith("Mac")) {
      return 8;
    }
    if (os.equals("Linux")) {
      return 02000;
    }
    throw refuseOsFlag(os, "O_APPEND");
  }

  static int oCreat() {
    String os = System.getProperty("os.name", "");
    if (os.startsWith("Mac")) {
      return 0x200;
    }
    if (os.equals("Linux")) {
      return 0100;
    }
    throw refuseOsFlag(os, "O_CREAT");
  }

  static int oTrunc() {
    String os = System.getProperty("os.name", "");
    if (os.startsWith("Mac")) {
      return 0x400;
    }
    if (os.equals("Linux")) {
      return 01000;
    }
    throw refuseOsFlag(os, "O_TRUNC");
  }

  static int oExcl() {
    String os = System.getProperty("os.name", "");
    if (os.startsWith("Mac")) {
      return 0x800;
    }
    if (os.equals("Linux")) {
      return 0200;
    }
    throw refuseOsFlag(os, "O_EXCL");
  }

  static int oNoctty() {
    String os = System.getProperty("os.name", "");
    if (os.startsWith("Mac")) {
      return 0x20000;
    }
    if (os.equals("Linux")) {
      return 0400;
    }
    throw refuseOsFlag(os, "O_NOCTTY");
  }

  /**
   * The mutable {@code nocldstop} cell (slot nocld58): upstream
   * {@code HsInt nocldstop = 0} in {@code rts/posix/Signals.c}, written
   * only by pinned unix {@code setStoppedChildFlag} via {@code poke} and
   * read by {@code queryStoppedChildFlag} and by {@code stg_sig_install}
   * (nonzero ORs {@code SA_NOCLDSTOP} into later {@code SIGCHLD}
   * installs). Exactly 64-bit {@code HsInt}: every bit pattern
   * round-trips. {@code volatile} supplies the JMM edge native plain
   * memory lacks: the poke release-publishes, peek and install acquire,
   * so a write on one Haskell thread is visible to the next peek/install
   * with no lock and no stale read. Initialised to 0 (no
   * {@code SA_NOCLDSTOP}), matching upstream.
   */
  private static volatile long nocldstopCell;

  /** Peeks the {@code nocldstop} {@code HsInt} (acquire read). */
  public static long readNoCldstop() {
    return nocldstopCell;
  }

  /** Pokes the {@code nocldstop} {@code HsInt} (release write). */
  public static void writeNoCldstop(long value) {
    nocldstopCell = value;
  }

  /**
   * One-way, idempotent native-profile selection. Passes the gate and the
   * OS gate, then binds libc (pipe/fcntl/close) and libposixsignal
   * (all-or-nothing, plus the ABI version gate), or throws leaving the pure
   * profile (and its refusal behavior) in force. Package-private: startup
   * selection and same-package checks only.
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
      oNonblock();
      nativeBinding = bind();
    }
  }

  // The restricted calls below (explicit library loads + downcall links)
  // are the entire native surface of this seam; the suppression is scoped
  // to this method only, and the JVM still requires
  // --enable-native-access at run time.
  @SuppressWarnings("restricted")
  private static Binding bind() {
    Linker linker = Linker.nativeLinker();
    // B3 I/O hot-path cold outlining: each selection phase below rides a
    // phase helper so bind stays under C2 FreqInlineSize. Behavior is
    // verbatim: same candidate order, same fail-closed exits.
    LibcHit libc = scanLibc();
    String sigloPath = sigloPath();
    SymbolLookup sigloLookup = loadSiglo(sigloPath);
    MemorySegment[] posiAddrs = resolvePosi(sigloLookup, sigloPath);
    // Wave 33H: link exactly one adapter eagerly — posi_abi_version
    // for the ABI gate below. Every other adapter links on first use
    // (see the hPipe/posix accessors), so selection stays fail-closed
    // on library/symbol/ABI problems while skipping ten adapter spins.
    try {
      MethodHandle hAbiVersion =
          linker.downcallHandle(
              posiAddrs[POSI_ABI_VERSION],
              POSI_DESCRIPTORS[POSI_ABI_VERSION],
              Linker.Option.captureCallState("errno"));
      int abi = checkAbi(hAbiVersion);
      if (abi != POSI_ABI) {
        throw failedAbiMismatch(abi);
      }
      return new Binding(libc.addrs(), posiAddrs, hAbiVersion, libc.path(), sigloPath);
    } catch (IllegalCallerException e) {
      throw new IllegalStateException(
          "REFUSED: PosixSignalOps native-profile selection denied while linking: " + e, e);
    } catch (IllegalStateException e) {
      throw e;
    } catch (RuntimeException e) {
      throw new IllegalStateException(
          "PosixSignalOps native-profile selection failed while linking: " + e, e);
    } catch (Throwable t) {
      throw new IllegalStateException(
          "PosixSignalOps native-profile selection failed on the ABI gate: " + t, t);
    }
  }

  /**
   * B3 I/O hot-path cold outlining: the winning frozen libc candidate for
   * {@link #bind} (pipe+fcntl+close, tried in frozen order). Same
   * fail-closed exit when no candidate provides every symbol.
   */
  private record LibcHit(String path, MemorySegment[] addrs) {}

  /** B3 I/O hot-path cold outlining: frozen-libc scan for {@link #bind}. */
  @SuppressWarnings("restricted")
  private static LibcHit scanLibc() {
    RuntimeException last = null;
    for (String candidate : PosixLibcLookup.candidates()) {
      SymbolLookup lookup;
      try {
        lookup = SymbolLookup.libraryLookup(candidate, Arena.global());
      } catch (RuntimeException e) {
        last = e;
        continue;
      }
      MemorySegment[] addrs = new MemorySegment[LIBC_NAMES.length];
      boolean complete = true;
      for (int i = 0; i < LIBC_NAMES.length; i++) {
        var found = lookup.find(LIBC_NAMES[i]);
        if (found.isEmpty()) {
          complete = false;
          break;
        }
        addrs[i] = found.get();
      }
      if (!complete) {
        continue;
      }
      return new LibcHit(candidate, addrs);
    }
    throw failedLibcScan(last);
  }

  /** B3 I/O hot-path cold outlining: cold libc-scan-failure constructor. */
  private static IllegalStateException failedLibcScan(RuntimeException last) {
    return new IllegalStateException(
        "PosixSignalOps native-profile selection failed: no frozen libc candidate"
            + " provided pipe+fcntl+close+raise"
            + (last == null ? "" : ": " + last),
        last);
  }

  /** B3 I/O hot-path cold outlining: pre-wiring seam read for {@link #bind}. */
  private static String sigloPath() {
    String sigloPath = System.getProperty(LIB_PROPERTY, "");
    if (sigloPath.isEmpty()) {
      throw new IllegalStateException(
          "REFUSED: PosixSignalOps native-profile selection needs -D" + LIB_PROPERTY
              + "=<absolute libposixsignal path>; the staged Make/Nix driver wires"
              + " the fixed installed path with hash/provenance");
    }
    return sigloPath;
  }

  /** B3 I/O hot-path cold outlining: siglo library load for {@link #bind}. */
  @SuppressWarnings("restricted")
  private static SymbolLookup loadSiglo(String sigloPath) {
    try {
      return SymbolLookup.libraryLookup(sigloPath, Arena.global());
    } catch (IllegalCallerException e) {
      throw new IllegalStateException(
          "REFUSED: PosixSignalOps siglo load denied while linking: " + e, e);
    } catch (RuntimeException e) {
      throw new IllegalStateException(
          "PosixSignalOps native-profile selection failed: cannot load " + sigloPath + ": " + e,
          e);
    }
  }

  /** B3 I/O hot-path cold outlining: frozen siglo symbol resolution for {@link #bind}. */
  private static MemorySegment[] resolvePosi(SymbolLookup sigloLookup, String sigloPath) {
    MemorySegment[] posiAddrs = new MemorySegment[POSI_NAMES.length];
    for (int i = 0; i < POSI_NAMES.length; i++) {
      String name = POSI_NAMES[i];
      posiAddrs[i] =
          sigloLookup
              .find(name)
              .orElseThrow(
                  () ->
                      new IllegalStateException(
                          "PosixSignalOps native-profile selection failed: missing symbol "
                              + name
                              + " in "
                              + sigloPath));
    }
    return posiAddrs;
  }

  /** B3 I/O hot-path cold outlining: cold ABI-mismatch constructor. */
  private static IllegalStateException failedAbiMismatch(int abi) {
    return new IllegalStateException(
        "REFUSED: PosixSignalOps siglo ABI mismatch: got " + abi + ", want " + POSI_ABI);
  }

  /** Calls {@code posi_abi_version()} through the eagerly linked ABI-gate adapter. */
  private static int checkAbi(MethodHandle hAbiVersion) throws Throwable {
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment state = arena.allocate(ERRNO_LAYOUT);
      return (int) hAbiVersion.invokeExact(state);
    }
  }

  /** Lazily links (and memoizes) one downcall adapter; thread-safe per lane. */
  @SuppressWarnings("restricted")
  private static MethodHandle linkLane(
      MemorySegment address, FunctionDescriptor descriptor, String name) {
    try {
      return Linker.nativeLinker()
          .downcallHandle(address, descriptor, Linker.Option.captureCallState("errno"));
    } catch (IllegalCallerException e) {
      throw new IllegalStateException(
          "REFUSED: PosixSignalOps native-profile selection denied while linking " + name + ": "
              + e,
          e);
    } catch (RuntimeException e) {
      throw new IllegalStateException(
          "PosixSignalOps downcall linking failed: " + name + ": " + e, e);
    }
  }

  /** Lazily links the variadic {@code fcntl} adapters (get/set arity). */
  @SuppressWarnings("restricted")
  private static MethodHandle linkFcntl(
      MemorySegment address, FunctionDescriptor descriptor, String name) {
    // fcntl is variadic: both arities link with firstVariadicArg(2). A
    // fixed-descriptor linkage delivers garbage varargs on Darwin/arm64
    // (observed); the variadic linkage round-trips exactly.
    try {
      return Linker.nativeLinker()
          .downcallHandle(
              address,
              descriptor,
              Linker.Option.captureCallState("errno"),
              Linker.Option.firstVariadicArg(2));
    } catch (IllegalCallerException e) {
      throw new IllegalStateException(
          "REFUSED: PosixSignalOps native-profile selection denied while linking " + name + ": "
              + e,
          e);
    } catch (RuntimeException e) {
      throw new IllegalStateException(
          "PosixSignalOps downcall linking failed: " + name + ": " + e, e);
    }
  }

  private static MethodHandle hPipe(Binding binding) {
    MethodHandle h = binding.hPipe;
    if (h != null) {
      return h;
    }
    synchronized (binding.handleLock) {
      h = binding.hPipe;
      if (h == null) {
        h = linkLane(binding.libcAddrs[LIBC_PIPE], DESC_PIPE, "pipe");
        binding.hPipe = h;
      }
      return h;
    }
  }

  private static MethodHandle hFcntlGet(Binding binding) {
    MethodHandle h = binding.hFcntlGet;
    if (h != null) {
      return h;
    }
    synchronized (binding.handleLock) {
      h = binding.hFcntlGet;
      if (h == null) {
        h = linkFcntl(binding.libcAddrs[LIBC_FCNTL], DESC_FCNTL_GET, "fcntl-get");
        binding.hFcntlGet = h;
      }
      return h;
    }
  }

  private static MethodHandle hFcntlSet(Binding binding) {
    MethodHandle h = binding.hFcntlSet;
    if (h != null) {
      return h;
    }
    synchronized (binding.handleLock) {
      h = binding.hFcntlSet;
      if (h == null) {
        h = linkFcntl(binding.libcAddrs[LIBC_FCNTL], DESC_FCNTL_SET, "fcntl-set");
        binding.hFcntlSet = h;
      }
      return h;
    }
  }

  private static MethodHandle hClose(Binding binding) {
    MethodHandle h = binding.hClose;
    if (h != null) {
      return h;
    }
    synchronized (binding.handleLock) {
      h = binding.hClose;
      if (h == null) {
        h = linkLane(binding.libcAddrs[LIBC_CLOSE], DESC_CLOSE, "close");
        binding.hClose = h;
      }
      return h;
    }
  }

  private static MethodHandle hRaise(Binding binding) {
    MethodHandle h = binding.hRaise;
    if (h != null) {
      return h;
    }
    synchronized (binding.handleLock) {
      h = binding.hRaise;
      if (h == null) {
        h = linkLane(binding.libcAddrs[LIBC_RAISE], DESC_RAISE, "raise");
        binding.hRaise = h;
      }
      return h;
    }
  }

  private static MethodHandle posi(Binding binding, int index) {
    MethodHandle h = binding.posi[index];
    if (h != null) {
      return h;
    }
    synchronized (binding.handleLock) {
      h = binding.posi[index];
      if (h == null) {
        h = linkLane(binding.posiAddrs[index], POSI_DESCRIPTORS[index], POSI_NAMES[index]);
        MethodHandle[] next = binding.posi.clone();
        next[index] = h;
        binding.posi = next;
      }
      return h;
    }
  }

  private static int capturedErrno(MemorySegment state) {
    return state.get(ValueLayout.JAVA_INT, 0);
  }

  private static IllegalStateException failed(String symbol, Throwable cause) {
    return new IllegalStateException(
        "PosixSignalOps downcall failed: " + symbol + ": " + cause, cause);
  }

  /** Serializes disposition changes, pipe open, and detach (see class javadoc). */
  private static final Object LOCK = new Object();

  private static boolean pipeOpen;
  private static int pipeReadFd = -1;
  private static int pipeWriteFd = -1;

  /** Terminal detach latch, set by {@link #close}; never unset. */
  private static boolean detached;

  /**
   * Loud reason recorded by the most recent {@code STG_SIG_ERR} return
   * (volatile: set under {@link #LOCK}, readable anywhere). Null when no
   * install has failed yet in this JVM. Every {@code -3} carries a reason;
   * no failure leg is quiet.
   */
  private static volatile String lastInstallError;

  /**
   * The loud reason for the most recent install failure. Package-private:
   * checks assert its presence and content.
   */
  static String lastInstallError() {
    return lastInstallError;
  }

  /**
   * Whether {@link #close} detached the managed ingress. Package-private:
   * checks assert the latch (terminal, idempotent).
   */
  static boolean isDetached() {
    synchronized (LOCK) {
      return detached;
    }
  }

  /**
   * Install the disposition for {@code sig} named by the logical SPI {@code
   * spi}, mirroring pinned {@code stg_sig_install} (without its mask
   * argument: the C library always installs the empty mask, the {@code
   * NULL}-mask path).
   *
   * <ul>
   *   <li>{@code STG_SIG_DFL}/{@code STG_SIG_IGN}: real install via {@code
   *   posi_install}; returns the prior logical SPI from {@link
   *   SignalHandlerStore}.</li>
   *   <li>{@code STG_SIG_HAN}/{@code STG_SIG_RST}: real install of the C
   *   async trampoline ({@code SA_SIGINFO}, plus {@code SA_RESETHAND} for
   *   RST) writing signo bytes to the process-lifetime self-pipe (opened
   *   first when needed); returns the prior logical SPI.</li>
   *   <li>Out-of-range signo, unsettable signo ({@code SIGKILL}/{@code
   *   SIGSTOP}, reported by the kernel), pipe-open failure, or any failing
   *   step: {@code STG_SIG_ERR}, store untouched, reason in {@link
   *   #lastInstallError}.</li>
   *   <li>Installed-but-restore-failed (the C call installed the
   *   disposition but its mask restore failed): {@code STG_SIG_ERR} with
   *   the new SPI nevertheless recorded (pinned native order — the record
   *   belongs to the installed disposition) and the installed fact loud in
   *   {@link #lastInstallError}.</li>
   * </ul>
   *
   * <p>A non-SPI value throws {@code REFUSED} (the native-{@code barf}
   * analog, without killing the host); the pure profile throws {@code
   * REFUSED}. Works before and after {@link #close}: detach never disables
   * disposition changes or reinstalls, which reuse the same pipe.
   *
   * @return the prior logical SPI, or {@code STG_SIG_ERR} ({@code -3})
   */
  public static int install(int sig, int spi) {
    Binding binding = nativeBinding;
    if (binding == null) {
      throw new IllegalStateException(
          "REFUSED: PosixSignalOps install requires the native profile;"
              + " pure profile has no libc binding");
    }
    synchronized (LOCK) {
      if (sig < 1 || sig >= SignalHandlerStore.nsig()) {
        return recordOutOfRange(sig);
      }
      boolean handler;
      if (spi == SignalHandlerStore.STG_SIG_DFL || spi == SignalHandlerStore.STG_SIG_IGN) {
        handler = false;
      } else if (spi == SignalHandlerStore.STG_SIG_HAN
          || spi == SignalHandlerStore.STG_SIG_RST) {
        handler = true;
      } else {
        throw refuseBadSpi(spi);
      }
      int writeFd = -1;
      if (handler) {
        try {
          ensureOpenLocked(binding);
        } catch (IllegalStateException e) {
          return recordPipeOpenFailure(sig, spi, e);
        } catch (Throwable t) {
          throw failed("install", t);
        }
        writeFd = pipeWriteFd;
      }
      try (Arena arena = Arena.ofConfined()) {
        MemorySegment state = arena.allocate(ERRNO_LAYOUT);
        int rc = (int) posi(binding, POSI_INSTALL).invokeExact(state, sig, spi, writeFd, nocldstopCell != 0L ? 1 : 0);
        if (rc == INSTALLED_RESTORE_FAILED) {
          // B3 I/O hot-path cold outlining: the installed-but-failed arm
          // rides recordRestoreFailed so install stays under C2
          // FreqInlineSize. Pinned native order is preserved.
          return recordRestoreFailed(sig, spi, state);
        }
        if (rc != 0) {
          return recordInstallErrno(sig, spi, state);
        }
        return SignalHandlerStore.record(sig, spi);
      } catch (IllegalStateException e) {
        throw e;
      } catch (Throwable t) {
        throw failed("install", t);
      }
    }
  }

  /**
   * B3 I/O hot-path cold outlining: installed-but-mask-restore-failed arm
   * for {@link #install}. Pinned native order: the record belongs to the
   * installed disposition, so the new SPI is recorded while still
   * returning {@code STG_SIG_ERR} with the installed fact loud.
   */
  private static int recordRestoreFailed(int sig, int spi, MemorySegment state) {
    int prior = SignalHandlerStore.record(sig, spi);
    lastInstallError =
        "PosixSignalOps install sig=" + sig + " spi=" + spi + " INSTALLED"
            + " but mask restore failed, C errno=" + capturedErrno(state)
            + " (store records the installed spi; prior was " + prior + ")";
    return SignalHandlerStore.STG_SIG_ERR;
  }

  /**
   * B3 I/O hot-path cold outlining: C-failure arm for {@link #install}.
   * Same reason, same return.
   */
  private static int recordInstallErrno(int sig, int spi, MemorySegment state) {
    lastInstallError =
        "PosixSignalOps install sig=" + sig + " spi=" + spi + " C errno=" + capturedErrno(state);
    return SignalHandlerStore.STG_SIG_ERR;
  }

  /**
   * B3 I/O hot-path cold outlining: out-of-range-signo arm for {@link
   * #install}. Same reason, same return.
   */
  private static int recordOutOfRange(int sig) {
    lastInstallError =
        "PosixSignalOps install sig=" + sig + " out of range 1.." + (SignalHandlerStore.nsig()
            - 1);
    return SignalHandlerStore.STG_SIG_ERR;
  }

  /**
   * B3 I/O hot-path cold outlining: non-SPI arm for {@link #install}.
   * Same refusal as the inline throw (the native-{@code barf} analog).
   */
  private static IllegalStateException refuseBadSpi(int spi) {
    return new IllegalStateException(
        "REFUSED: PosixSignalOps install bad spi " + spi + " (want one of -1,-2,-4,-5)");
  }

  /**
   * B3 I/O hot-path cold outlining: pipe-open-failure arm for {@link
   * #install}. Same reason, same return.
   */
  private static int recordPipeOpenFailure(int sig, int spi, IllegalStateException e) {
    lastInstallError =
        "PosixSignalOps install sig=" + sig + " spi=" + spi + " pipe open failed: " + e;
    return SignalHandlerStore.STG_SIG_ERR;
  }

  /**
   * The read end of the process-lifetime self-pipe, opening the pipe on
   * first use. The write end is {@code O_NONBLOCK} and read-back verified;
   * the read end stays blocking. Requires the native profile; refuses after
   * {@link #close} (terminal detach stops handing out the fds). This is the
   * fd the staged scheduler-owner ingress will drain; bytes are delivered
   * signo octets written by the async trampoline.
   *
   * @return the read-end fd (nonnegative, stable for the JVM lifetime)
   */
  public static int pipeReadFd() {
    Binding binding = nativeBinding;
    if (binding == null) {
      throw new IllegalStateException(
          "REFUSED: PosixSignalOps pipeReadFd requires the native profile;"
              + " pure profile has no libc binding");
    }
    synchronized (LOCK) {
      if (detached) {
        throw new IllegalStateException(
            "REFUSED: PosixSignalOps pipeReadFd after terminal detach;"
                + " the managed ingress is gone and the fds stay with the pipe");
      }
      ensureOpenLocked(binding);
      return pipeReadFd;
    }
  }

  /**
   * The write end of the process-lifetime self-pipe, opening the pipe on
   * first use. Package-private: the synthetic producer for checks (the
   * async trampoline publishes the fd through the C library instead).
   * Requires the native profile; refuses after {@link #close}, like {@link
   * #pipeReadFd}.
   *
   * @return the write-end fd (nonnegative, distinct from {@link #pipeReadFd})
   */
  static int pipeWriteFd() {
    Binding binding = nativeBinding;
    if (binding == null) {
      throw new IllegalStateException(
          "REFUSED: PosixSignalOps pipeWriteFd requires the native profile;"
              + " pure profile has no libc binding");
    }
    synchronized (LOCK) {
      if (detached) {
        throw new IllegalStateException(
            "REFUSED: PosixSignalOps pipeWriteFd after terminal detach;"
                + " the managed ingress is gone and the fds stay with the pipe");
      }
      ensureOpenLocked(binding);
      return pipeWriteFd;
    }
  }

  /**
   * Opens the process-lifetime pipe when not yet open. Callers hold {@link
   * #LOCK}. A creation failure closes the just-created fds and throws: that
   * cleanup is provably prepublication (publication implies an open pipe,
   * so a failed creation means no handler was ever published). A
   * successfully opened pipe is never closed or replaced.
   */
  private static void ensureOpenLocked(Binding binding) {
    if (pipeOpen) {
      return;
    }
    int nonblock = oNonblock();
    // B3 I/O hot-path cold outlining: every failure leg below rides a
    // cold helper so this opener stays under C2 FreqInlineSize.
    // Behavior is verbatim: same closes, same messages.
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment state = arena.allocate(ERRNO_LAYOUT);
      MemorySegment fds = arena.allocate(8);
      fds.fill((byte) 0);
      int rc = (int) hPipe(binding).invokeExact(state, fds);
      if (rc != 0) {
        throw failedPipeOpen(capturedErrno(state));
      }
      int rd = fds.get(ValueLayout.JAVA_INT, 0);
      int wr = fds.get(ValueLayout.JAVA_INT, 4);
      if (rd < 0 || wr < 0 || rd == wr) {
        closeBoth(binding, state, rd, wr);
        throw failedPipeFds(rd, wr);
      }
      int flags = (int) hFcntlGet(binding).invokeExact(state, wr, F_GETFL);
      if (flags < 0) {
        int errno = capturedErrno(state);
        closeBoth(binding, state, rd, wr);
        throw failedFcntlGet(errno);
      }
      rc = (int) hFcntlSet(binding).invokeExact(state, wr, F_SETFL, flags | nonblock);
      if (rc != 0) {
        int errno = capturedErrno(state);
        closeBoth(binding, state, rd, wr);
        throw failedFcntlSet(errno);
      }
      int check = (int) hFcntlGet(binding).invokeExact(state, wr, F_GETFL);
      if (check < 0 || (check & nonblock) == 0) {
        closeBoth(binding, state, rd, wr);
        throw refuseBlockedPipe(check);
      }
      pipeReadFd = rd;
      pipeWriteFd = wr;
      pipeOpen = true;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw failed("pipeReadFd", t);
    }
  }

  /**
   * B3 I/O hot-path cold outlining: close both just-created fds on a
   * failed pipe open (provably prepublication cleanup).
   */
  private static void closeBoth(Binding binding, MemorySegment state, int rd, int wr) {
    closeBestEffort(binding, state, rd);
    closeBestEffort(binding, state, wr);
  }

  /** B3 I/O hot-path cold outlining: cold pipe-failure constructor. */
  private static IllegalStateException failedPipeOpen(int errno) {
    return new IllegalStateException("PosixSignalOps pipe failed, errno=" + errno);
  }

  /** B3 I/O hot-path cold outlining: cold unusable-fds constructor. */
  private static IllegalStateException failedPipeFds(int rd, int wr) {
    return new IllegalStateException(
        "PosixSignalOps pipe returned unusable fds rd=" + rd + " wr=" + wr);
  }

  /** B3 I/O hot-path cold outlining: cold F_GETFL-failure constructor. */
  private static IllegalStateException failedFcntlGet(int errno) {
    return new IllegalStateException("PosixSignalOps fcntl F_GETFL failed, errno=" + errno);
  }

  /** B3 I/O hot-path cold outlining: cold F_SETFL-failure constructor. */
  private static IllegalStateException failedFcntlSet(int errno) {
    return new IllegalStateException("PosixSignalOps fcntl F_SETFL failed, errno=" + errno);
  }

  /** B3 I/O hot-path cold outlining: cold blocking-pipe refusal constructor. */
  private static IllegalStateException refuseBlockedPipe(int check) {
    return new IllegalStateException(
        "REFUSED: PosixSignalOps O_NONBLOCK bit did not read back on the write end"
            + " (flags=" + check + "); refusing a blocking self-pipe");
  }

  /**
   * Fail-closed signo-range gate for the in-package observation rows
   * ({@link #describe}, {@link #restoreDisposition}). An out-of-range
   * signo refuses loudly with the named range BEFORE any native contact —
   * the same bound {@link SignalHandlerStore} and {@link #install} enforce
   * — instead of surfacing as a raw native {@code EINVAL} round-trip.
   * The pure-profile refusal above stays first, so pure behavior is unchanged.
   */
  private static void checkSigRange(String what, int sig) {
    int bound = SignalHandlerStore.nsig();
    if (sig < 1 || sig >= bound) {
      throw refuseBadSig(what, sig, bound);
    }
  }

  /** B3 I/O hot-path cold outlining: cold bad-signo refusal constructor. */
  private static IllegalStateException refuseBadSig(String what, int sig, int bound) {
    return new IllegalStateException(
        "REFUSED: PosixSignalOps " + what + " signo " + sig
            + " outside 1.." + (bound - 1));
  }

  /**
   * B3 I/O hot-path cold outlining: cold failure constructors for the
   * native observation rows, so those rows carry zero string
   * concatenation. Same messages as the inline throws they replace.
   */
  private static IllegalStateException failedDescribe(int sig, int errno) {
    return new IllegalStateException(
        "PosixSignalOps describe sig=" + sig + " failed, errno=" + errno);
  }

  /** B3 I/O hot-path cold outlining: cold mask-snapshot-failure constructor. */
  private static IllegalStateException failedMaskSnapshot(int errno) {
    return new IllegalStateException("PosixSignalOps maskSnapshot failed, errno=" + errno);
  }

  /** B3 I/O hot-path cold outlining: cold bad-mask-length constructor. */
  private static IllegalStateException failedMaskLength(int n) {
    return new IllegalStateException("PosixSignalOps maskSnapshot bad length " + n);
  }

  /** B3 I/O hot-path cold outlining: cold restore-failure constructor. */
  private static IllegalStateException failedRestore(int sig, int errno) {
    return new IllegalStateException(
        "PosixSignalOps restoreDisposition sig=" + sig + " failed, errno=" + errno);
  }

  /** Single best-effort {@code close(2)}; ignores negative fds and failures. */
  private static void closeBestEffort(Binding binding, MemorySegment state, int fd) {
    if (fd < 0) {
      return;
    }
    try {
      // Assigned for the exact invokeExact signature; the value is ignored.
      int closeRc = (int) hClose(binding).invokeExact(state, fd);
    } catch (Throwable ignored) {
      // Best effort only.
    }
  }

  /**
   * TERMINAL idempotent managed-ingress detach. Sets a one-way latch and
   * returns; touches nothing native (no uninstall, no fd close or
   * invalidation, no unload — the pipe, the dispositions, and the library
   * stay alive until the owned JVM exits). After detach the fd accessors
   * refuse, while {@link #install} keeps supporting all disposition changes
   * and reinstalls on the same pipe. Late handler writes still occur and
   * are safely ignored (absorbed by the live bounded pipe, or
   * EAGAIN-counted when full). Total in every profile.
   */
  public static void close() {
    synchronized (LOCK) {
      detached = true;
    }
  }

  /**
   * Observes the current disposition of {@code sig} without changing it.
   * Package-private: in-package observation for checks and diagnostics.
   * Requires the native profile; an out-of-range signo refuses loudly
   * (named-range {@code REFUSED}) before any native contact.
   *
   * @return {@code {kind, flags, maskEmpty}} with kind one of {@link
   *     #KIND_DFL}, {@link #KIND_IGN}, {@link #KIND_TRAMP}, {@link
   *     #KIND_OTHER}
   */
  static int[] describe(int sig) {
    Binding binding = nativeBinding;
    if (binding == null) {
      throw new IllegalStateException(
          "REFUSED: PosixSignalOps describe requires the native profile");
    }
    checkSigRange("describe", sig);
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment state = arena.allocate(ERRNO_LAYOUT);
      MemorySegment kind = arena.allocate(ValueLayout.JAVA_INT);
      MemorySegment flags = arena.allocate(ValueLayout.JAVA_INT);
      MemorySegment empty = arena.allocate(ValueLayout.JAVA_INT);
      int rc =
          (int) posi(binding, POSI_DESCRIBE).invokeExact(state, sig, kind, flags, empty);
      if (rc != 0) {
        // B3 I/O hot-path cold outlining: cold constructor, zero
        // concatenation here.
        throw failedDescribe(sig, capturedErrno(state));
      }
      return new int[] {
        kind.get(ValueLayout.JAVA_INT, 0),
        flags.get(ValueLayout.JAVA_INT, 0),
        empty.get(ValueLayout.JAVA_INT, 0),
      };
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw failed("describe", t);
    }
  }

  /**
   * Snapshots the calling thread's signal mask as an opaque bitmap (byte
   * {@code i} is 1 iff sig {@code i} is blocked). Package-private:
   * in-package observation for checks; snapshots compare with plain byte
   * equality (no layout is interpreted). Requires the native profile.
   */
  static byte[] maskSnapshot() {
    Binding binding = nativeBinding;
    if (binding == null) {
      throw new IllegalStateException(
          "REFUSED: PosixSignalOps maskSnapshot requires the native profile");
    }
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment state = arena.allocate(ERRNO_LAYOUT);
      MemorySegment out = arena.allocate(128);
      out.fill((byte) 0);
      MemorySegment len = arena.allocate(ValueLayout.JAVA_INT);
      int rc = (int) posi(binding, POSI_MASK_SNAPSHOT).invokeExact(state, out, 128, len);
      if (rc != 0) {
        // B3 I/O hot-path cold outlining: cold constructors, zero
        // concatenation here.
        throw failedMaskSnapshot(capturedErrno(state));
      }
      int n = len.get(ValueLayout.JAVA_INT, 0);
      if (n < 0 || n > 128) {
        throw failedMaskLength(n);
      }
      return out.asSlice(0, n).toArray(ValueLayout.JAVA_BYTE);
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw failed("maskSnapshot", t);
    }
  }

  /**
   * Restores a previously observed DFL/IGN disposition with its exact
   * flags. Package-private: in-package diagnostic/restore (checks restore
   * scratch signals exactly, since close() deliberately never uninstalls).
   * Requires the native profile; an out-of-range signo refuses loudly
   * (named-range {@code REFUSED}) before any native contact.
   */
  static void restoreDisposition(int sig, int kind, int flags) {
    Binding binding = nativeBinding;
    if (binding == null) {
      throw new IllegalStateException(
          "REFUSED: PosixSignalOps restoreDisposition requires the native profile");
    }
    checkSigRange("restoreDisposition", sig);
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment state = arena.allocate(ERRNO_LAYOUT);
      int rc = (int) posi(binding, POSI_RESTORE).invokeExact(state, sig, kind, flags);
      if (rc != 0) {
        // B3 I/O hot-path cold outlining: cold constructor, zero
        // concatenation here.
        throw failedRestore(sig, capturedErrno(state));
      }
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw failed("restoreDisposition", t);
    }
  }

  /**
   * Cumulative async full-pipe drops. Package-private: checks assert zero
   * before any delivery; the integration phase proves the accounting.
   * Requires the native profile.
   */
  static long lostEagain() {
    Binding binding = nativeBinding;
    if (binding == null) {
      throw new IllegalStateException(
          "REFUSED: PosixSignalOps lostEagain requires the native profile");
    }
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment state = arena.allocate(ERRNO_LAYOUT);
      return (long) posi(binding, POSI_LOST_EAGAIN).invokeExact(state);
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw failed("lostEagain", t);
    }
  }

  /**
   * Cumulative async non-EAGAIN write failures. Package-private: checks
   * assert zero before any delivery. Requires the native profile.
   */
  static long lostError() {
    Binding binding = nativeBinding;
    if (binding == null) {
      throw new IllegalStateException(
          "REFUSED: PosixSignalOps lostError requires the native profile");
    }
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment state = arena.allocate(ERRNO_LAYOUT);
      return (long) posi(binding, POSI_LOST_ERROR).invokeExact(state);
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw failed("lostError", t);
    }
  }

  /*
   * Note [W276-s3d Mask-safe raise cleanup]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * `raiseMasked` blocks exactly one signo, raises it against the
   * calling thread, and restores the exact prior mask in a finally
   * leg, so no blocked-mask state can leak on any path (raise
   * failure, downcall fault, or refusal). SIGKILL/SIGSTOP can never
   * be blocked or caught, so raising them masked is refused before
   * native contact, as is any out-of-range signo. The pending
   * signal delivers when the prior mask is restored (the POSIX
   * unblock point), which is the documented cleanup semantics here.
   * Mask surgery rides the sibling {@link PosixTermOps} sigset lane
   * (its native profile must be selected first); raise rides this
   * class's frozen libc lane.
   */
  static int sigStop() {
    return System.getProperty("os.name", "").startsWith("Mac") ? 17 : 19;
  }

  /** Fail-closed gate for {@link #raiseMasked}: in-range signo, never SIGKILL/SIGSTOP. */
  static void checkRaiseable(int sig) {
    checkSigRange("raiseMasked", sig);
    if (sig == 9 || sig == sigStop()) {
      throw refuseUnraiseable(sig);
    }
  }

  private static IllegalStateException refuseUnraiseable(int sig) {
    return new IllegalStateException(
        "REFUSED: PosixSignalOps raiseMasked signo " + sig + " is SIGKILL/SIGSTOP"
            + " (unblockable, uncatchable); refusing masked raise");
  }

  private static IllegalStateException failedRaiseMask(int sig, int rc) {
    return new IllegalStateException(
        "PosixSignalOps raiseMasked sig=" + sig + " mask surgery failed, rc=" + rc);
  }

  private static IllegalStateException failedRaiseRestore(int sig, int rc) {
    return new IllegalStateException(
        "REFUSED: PosixSignalOps raiseMasked sig=" + sig
            + " prior-mask restore failed, rc=" + rc + " (mask may be leaked)");
  }

  /**
   * Blocks {@code sig}, raises it against the calling thread via libc
   * {@code raise(3)}, and always restores the exact prior mask (see
   * Note [W276-s3d Mask-safe raise cleanup]). Requires both this
   * class's and {@link PosixTermOps}' native profiles.
   *
   * @return the libc {@code raise} return (0 delivered/pending, -1 with
   *     the errno in {@link DeviceErrno})
   */
  public static int raiseMasked(int sig) {
    Binding binding = nativeBinding;
    if (binding == null) {
      throw new IllegalStateException(
          "REFUSED: PosixSignalOps raiseMasked requires the native profile");
    }
    if (!PosixTermOps.isNativeProfile()) {
      throw new IllegalStateException(
          "REFUSED: PosixSignalOps raiseMasked requires the PosixTermOps native"
              + " profile (sigset/sigprocmask lane) selected first");
    }
    checkRaiseable(sig);
    int bytes = PosixTermOps.sigsetBytes();
    try (NativeSegment set = new NativeSegment(bytes);
        NativeSegment old = new NativeSegment(bytes)) {
      Addr setAddr = set.addr(0);
      Addr oldAddr = old.addr(0);
      int rcSet = PosixTermOps.sigemptyset(setAddr);
      int rcAdd = rcSet == 0 ? PosixTermOps.sigaddset(setAddr, sig) : rcSet;
      int rcBlock =
          rcAdd == 0 ? PosixTermOps.sigprocmask(PosixTermOps.sigBlock(), setAddr, oldAddr) : rcAdd;
      if (rcBlock != 0) {
        throw failedRaiseMask(sig, rcBlock);
      }
      int raiseRc;
      Throwable primary = null;
      try {
        raiseRc = invokeRaise(binding, sig);
      } catch (Throwable t) {
        primary = t;
        raiseRc = -1;
      }
      int rcRestore = PosixTermOps.sigprocmask(PosixTermOps.sigSetmask(), oldAddr, null);
      if (rcRestore != 0) {
        IllegalStateException restoreFailure = failedRaiseRestore(sig, rcRestore);
        if (primary != null) {
          primary.addSuppressed(restoreFailure);
        } else {
          throw restoreFailure;
        }
      }
      if (primary != null) {
        if (primary instanceof IllegalStateException ise) {
          throw ise;
        }
        throw failed("raiseMasked", primary);
      }
      return raiseRc;
    }
  }

  /** One libc {@code raise(sig)} downcall; errno recorded exactly on -1. */
  private static int invokeRaise(Binding binding, int sig) {
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment state = arena.allocate(ERRNO_LAYOUT);
      int rc = (int) hRaise(binding).invokeExact(state, sig);
      if (rc == -1) {
        DeviceErrno.set(capturedErrno(state));
      }
      return rc;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw failed("raise", t);
    }
  }
}
