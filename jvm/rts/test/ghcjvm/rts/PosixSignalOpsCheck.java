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
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;

/**
 * Signal-facility checks (Goal 0028): {@link PosixSignalOps} pure-profile
 * refusal, native-profile selection (libc + libposixsignal with the ABI
 * gate), real DFL/IGN installs, real HAN/RST trampoline installs (kind,
 * flags, and empty mask verified by readback), loud {@code -3} paths with
 * byte-exact zero-host-effect proofs (INT disposition and signal mask read
 * back unchanged), unsettable/invalid signi, bad-SPI refusal, the
 * deterministic installed-but-restore-failed injected probe (record-while-
 * ERR in pinned native order), self-pipe
 * synthetic roundtrip, {@code O_NONBLOCK} overflow to {@code EAGAIN} with
 * exact drain, same-pipe reuse across reinstalls, TERMINAL detach
 * idempotence with post-detach reinstall support, and late-write safety via
 * captured fds.
 *
 * <p>ABSOLUTELY NO real signal delivery happens here: no {@code kill}, no
 * {@code raise}, no self-delivery. The only host mutations are disposition
 * flips on two per-OS scratch signals (with exact save/restore and a zero-
 * lasting-effect assertion), transient signal blocks interior to {@code
 * posi_install} (restored before return), and the owned process-lifetime
 * self-pipe (never closed, per the adopted lifecycle). The pinned {@code
 * SIGINT} disposition is never touched. Async accounting stays zero
 * throughout (no delivery, so no async drops by construction).
 *
 * <p>Run (pre-wiring seam: the just-built library path): {@code timeout 300
 * java -Xmx1g --enable-native-access=ALL-UNNAMED
 * -Dghcjvm.posi.lib=/tmp/sig-native/libposixsignal.dylib -cp <classes>
 * ghcjvm.rts.PosixSignalOpsCheck}. Exits nonzero on any failure. Runs in
 * its own JVM (program-wide store, process dispositions, terminal latch).
 *
 * <p>TEST-ONLY SCAFFOLD: this file binds its own {@code read}/{@code write}
 * downcalls from the same frozen libc candidates purely to drive the
 * synthetic pipe producer/consumer. Disposition and mask observation goes
 * through {@code PosixSignalOps.describe}/{@code maskSnapshot} (the C
 * library owns the structs); no sigaction layout appears here.
 */
public final class PosixSignalOpsCheck {
  private PosixSignalOpsCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  private static void expectRefused(String name, Runnable r) {
    try {
      r.run();
      check(name, false, "expected REFUSED, returned normally");
    } catch (IllegalStateException e) {
      check(name, e.getMessage() != null && e.getMessage().startsWith("REFUSED"),
          "wrong refusal: " + e.getMessage());
    } catch (Throwable t) {
      check(name, false, "wrong throwable: " + t);
    }
  }

  // ------------------------------------------------------------------
  // Local pins (deliberate narrow-compile duplication, self-verifying).
  // ------------------------------------------------------------------

  /** Darwin-first gate, same shape as {@link DeviceErrno}. */
  private static final boolean DARWIN =
      System.getProperty("os.name", "").startsWith("Mac");

  /** Try-again, 35 on Darwin, 11 on Linux ({@link DeviceErrno#EAGAIN}). */
  private static final int EAGAIN = DARWIN ? 35 : 11;

  /** Invalid argument, 22 on both profiles (POSIX); the pinned injected errno. */
  private static final int EINVAL = 22;

  private static final int SIGINT = 2;
  private static final int SIGURG = DARWIN ? 16 : 23;
  private static final int SIGWINCH = 28;
  private static final int SIGKILL = 9;
  private static final int SIGSTOP = DARWIN ? 17 : 19;

  /** SA_SIGINFO: 0x40 Darwin FACT (SDK sys/signal.h), 0x4 Linux RECORDED. */
  private static final int SA_SIGINFO = DARWIN ? 0x40 : 0x4;

  /**
   * RST readback on sigaction-get: Darwin reports SA_SIGINFO only (0x40) —
   * XNU synthesizes get-flags without SA_RESETHAND (the set path arms the
   * internal ps_sigreset bit, which delivery honors by resetting to DFL);
   * Linux reports the stored word verbatim (0x80000004 RECORDED). One-shot
   * arming is delivery-proven only (integration phase, owned children).
   */
  private static final int SA_RST_OBSERVED = DARWIN ? 0x40 : 0x80000004;

  /** Hang-guard on the overflow fill; the proven-nonblocking write end always stops first. */
  private static final int FILL_CAP = 4_000_000;

  private static final int DFL = SignalHandlerStore.STG_SIG_DFL;
  private static final int IGN = SignalHandlerStore.STG_SIG_IGN;
  private static final int ERR = SignalHandlerStore.STG_SIG_ERR;
  private static final int HAN = SignalHandlerStore.STG_SIG_HAN;
  private static final int RST = SignalHandlerStore.STG_SIG_RST;

  // ------------------------------------------------------------------
  // Test-only scaffold: read/write (NOT lane helpers).
  // ------------------------------------------------------------------

  private static MethodHandle readHandle;
  private static MethodHandle writeHandle;
  private static MemoryLayout errnoLayout;
  private static String scaffoldLibrary;

  /** Errno captured by the most recent scaffold call (this check is single-threaded). */
  private static int lastErrno;

  @SuppressWarnings("restricted")
  private static void bindScaffold() {
    Linker linker = Linker.nativeLinker();
    errnoLayout = Linker.Option.captureStateLayout();
    RuntimeException last = null;
    for (String candidate : PosixSignalOps.LIBRARY_CANDIDATES) {
      SymbolLookup lookup;
      try {
        lookup = SymbolLookup.libraryLookup(candidate, Arena.global());
      } catch (RuntimeException e) {
        last = e;
        continue;
      }
      var read = lookup.find("read");
      var write = lookup.find("write");
      if (read.isEmpty() || write.isEmpty()) {
        continue;
      }
      try {
        readHandle =
            linker.downcallHandle(
                read.get(),
                FunctionDescriptor.of(
                    ValueLayout.JAVA_LONG,
                    ValueLayout.JAVA_INT,
                    ValueLayout.ADDRESS,
                    ValueLayout.JAVA_LONG),
                Linker.Option.captureCallState("errno"));
        writeHandle =
            linker.downcallHandle(
                write.get(),
                FunctionDescriptor.of(
                    ValueLayout.JAVA_LONG,
                    ValueLayout.JAVA_INT,
                    ValueLayout.ADDRESS,
                    ValueLayout.JAVA_LONG),
                Linker.Option.captureCallState("errno"));
        scaffoldLibrary = candidate;
        return;
      } catch (RuntimeException e) {
        last = e;
      }
    }
    throw new IllegalStateException(
        "PosixSignalOpsCheck scaffold binding failed: no frozen libc candidate provided"
            + " read+write"
            + (last == null ? "" : ": " + last),
        last);
  }

  /** TEST-ONLY inject handle, bound lazily from the same siglo (production never binds it). */
  private static MethodHandle injectHandle;

  /**
   * Arms the deterministic installed-but-restore-failed one-shot through an
   * independent direct binding of the TEST-ONLY {@code
   * posi_inject_restore_fail_once} symbol. The same library path resolves to
   * the same loaded library, so the flag is shared with the {@link
   * PosixSignalOps} binding; production code never calls this.
   */
  @SuppressWarnings("restricted")
  private static void armInjectRestoreFail() {
    try {
      if (injectHandle == null) {
        String sigloPath = System.getProperty(PosixSignalOps.LIB_PROPERTY, "");
        if (sigloPath.isEmpty()) {
          throw new IllegalStateException(
              "REFUSED: PosixSignalOpsCheck inject arm needs -D" + PosixSignalOps.LIB_PROPERTY
                  + "=<absolute libposixsignal path>");
        }
        SymbolLookup siglo = SymbolLookup.libraryLookup(sigloPath, Arena.global());
        MemorySegment addr =
            siglo
                .find("posi_inject_restore_fail_once")
                .orElseThrow(
                    () ->
                        new IllegalStateException(
                            "missing symbol posi_inject_restore_fail_once in " + sigloPath));
        injectHandle =
            Linker.nativeLinker()
                .downcallHandle(
                    addr,
                    FunctionDescriptor.of(ValueLayout.JAVA_INT),
                    Linker.Option.captureCallState("errno"));
      }
      try (Arena arena = Arena.ofConfined()) {
        MemorySegment state = arena.allocate(errnoLayout);
        int rc = (int) injectHandle.invokeExact(state);
        lastErrno = state.get(ValueLayout.JAVA_INT, 0);
        if (rc != 0) {
          throw new IllegalStateException("inject arm failed, rc=" + rc);
        }
      }
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw new IllegalStateException("inject arm failed: " + t, t);
    }
  }

  /** Observed disposition: handler kind, raw flags, mask-emptiness bit. */
  private static final class Disp {
    final int kind;
    final int flags;
    final int maskEmpty;

    Disp(int[] observed) {
      this.kind = observed[0];
      this.flags = observed[1];
      this.maskEmpty = observed[2];
    }

    boolean sameAs(Disp other) {
      return kind == other.kind && flags == other.flags && maskEmpty == other.maskEmpty;
    }

    @Override
    public String toString() {
      return "kind=" + kind + " flags=" + flags + " maskEmpty=" + maskEmpty;
    }
  }

  private static Disp getDisposition(int sig) {
    return new Disp(PosixSignalOps.describe(sig));
  }

  private static long writeBytes(int fd, byte[] bytes) {
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment state = arena.allocate(errnoLayout);
      MemorySegment buf = arena.allocate(bytes.length);
      MemorySegment.copy(MemorySegment.ofArray(bytes), 0, buf, 0, bytes.length);
      long rc = (long) writeHandle.invokeExact(state, fd, buf, (long) bytes.length);
      lastErrno = state.get(ValueLayout.JAVA_INT, 0);
      return rc;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw new IllegalStateException("scaffold write failed: " + t, t);
    }
  }

  private static long writeOne(int fd, byte value) {
    return writeBytes(fd, new byte[] {value});
  }

  /**
   * Reads exactly {@code count} bytes (looping over short reads). Every call
   * site only asks for bytes already proven present, so this never blocks.
   */
  private static byte[] readN(int fd, int count) {
    byte[] out = new byte[count];
    int got = 0;
    while (got < count) {
      int want = Math.min(count - got, 65536);
      try (Arena arena = Arena.ofConfined()) {
        MemorySegment state = arena.allocate(errnoLayout);
        MemorySegment buf = arena.allocate(want);
        long rc = (long) readHandle.invokeExact(state, fd, buf, (long) want);
        lastErrno = state.get(ValueLayout.JAVA_INT, 0);
        if (rc <= 0) {
          throw new IllegalStateException(
              "scaffold read short: got " + got + " of " + count + " rc=" + rc
                  + " errno=" + lastErrno);
        }
        MemorySegment.copy(buf, 0, MemorySegment.ofArray(out), got, (int) rc);
        got += (int) rc;
      } catch (IllegalStateException e) {
        throw e;
      } catch (Throwable t) {
        throw new IllegalStateException("scaffold read failed: " + t, t);
      }
    }
    return out;
  }

  private static Disp savedUrg;
  private static Disp savedWinch;
  private static int savedRfd = -1;
  private static int savedWfd = -1;

  public static void main(String[] args) {
    try {
      phasePureRefusals();
      PosixSignalOps.selectNativeProfile();
      check("native profile selected", PosixSignalOps.isNativeProfile(), "still pure");
      String bound = PosixSignalOps.boundLibrary();
      System.out.println("bound libraries: " + bound);
      check("siglo bound", bound.contains("libposixsignal"), bound);
      bindScaffold();
      System.out.println("scaffold libc: " + scaffoldLibrary);
      phaseDispositions();
      phaseHandlers();
      phaseErrPaths();
      phaseInstalledRestoreFail();
      phasePipe();
      phaseReinstalls();
      phaseDetach();
    } catch (Throwable t) {
      check("no unexpected throwable", false, String.valueOf(t));
    } finally {
      bestEffortRestore();
    }
    System.out.println(
        "PosixSignalOpsCheck: " + passed + " passed, " + FAILURES.size() + " failed");
    if (!FAILURES.isEmpty()) {
      System.exit(1);
    }
  }

  private static void phasePureRefusals() {
    // NOTE: close() is deliberately NOT called here: the detach latch is
    // terminal for the JVM, and every later phase needs the accessors.
    expectRefused("install pure-profile", () -> PosixSignalOps.install(SIGURG, DFL));
    expectRefused("pipeReadFd pure-profile", () -> PosixSignalOps.pipeReadFd());
    expectRefused("pipeWriteFd pure-profile", () -> PosixSignalOps.pipeWriteFd());
    check("lastInstallError null before any failure",
        PosixSignalOps.lastInstallError() == null, "set");
    check("not detached before close", !PosixSignalOps.isDetached(), "latched");
  }

  private static void phaseDispositions() {
    savedUrg = getDisposition(SIGURG);
    savedWinch = getDisposition(SIGWINCH);
    check("URG original DFL", savedUrg.kind == PosixSignalOps.KIND_DFL, savedUrg.toString());
    check("URG original mask empty", savedUrg.maskEmpty == 1, savedUrg.toString());
    check("WINCH original DFL",
        savedWinch.kind == PosixSignalOps.KIND_DFL, savedWinch.toString());
    check("WINCH original mask empty", savedWinch.maskEmpty == 1, savedWinch.toString());
    System.out.println("observed original flags: URG=" + savedUrg.flags
        + " WINCH=" + savedWinch.flags + " (recorded, restored exactly; not asserted)");

    check("install URG IGN returns DFL",
        PosixSignalOps.install(SIGURG, IGN) == DFL, "wrong prior");
    check("store URG IGN", SignalHandlerStore.priorSpi(SIGURG) == IGN, "not recorded");
    Disp urgIgn = getDisposition(SIGURG);
    check("URG disposition IGN", urgIgn.kind == PosixSignalOps.KIND_IGN, urgIgn.toString());
    check("URG disposition flags 0", urgIgn.flags == 0, urgIgn.toString());
    check("URG disposition mask empty", urgIgn.maskEmpty == 1, urgIgn.toString());
    check("install URG IGN again returns IGN (idempotent)",
        PosixSignalOps.install(SIGURG, IGN) == IGN, "wrong prior");
    check("install URG DFL returns IGN",
        PosixSignalOps.install(SIGURG, DFL) == IGN, "wrong prior");
    Disp urgDfl = getDisposition(SIGURG);
    check("URG disposition DFL", urgDfl.kind == PosixSignalOps.KIND_DFL, urgDfl.toString());

    check("install WINCH IGN returns DFL",
        PosixSignalOps.install(SIGWINCH, IGN) == DFL, "wrong prior");
    Disp winchIgn = getDisposition(SIGWINCH);
    check("WINCH disposition IGN", winchIgn.kind == PosixSignalOps.KIND_IGN, winchIgn.toString());
    check("install WINCH DFL returns IGN",
        PosixSignalOps.install(SIGWINCH, DFL) == IGN, "wrong prior");
    check("store WINCH DFL", SignalHandlerStore.priorSpi(SIGWINCH) == DFL, "not recorded");
  }

  private static void phaseHandlers() {
    check("install URG HAN returns DFL (prior)",
        PosixSignalOps.install(SIGURG, HAN) == DFL, "wrong prior");
    Disp urgHan = getDisposition(SIGURG);
    check("URG disposition TRAMP", urgHan.kind == PosixSignalOps.KIND_TRAMP, urgHan.toString());
    check("URG HAN flags SA_SIGINFO", urgHan.flags == SA_SIGINFO, urgHan.toString());
    check("URG HAN mask empty", urgHan.maskEmpty == 1, urgHan.toString());
    check("store URG HAN", SignalHandlerStore.priorSpi(SIGURG) == HAN, "not recorded");

    check("install URG RST returns HAN",
        PosixSignalOps.install(SIGURG, RST) == HAN, "wrong prior");
    Disp urgRst = getDisposition(SIGURG);
    check("URG disposition TRAMP", urgRst.kind == PosixSignalOps.KIND_TRAMP, urgRst.toString());
    check("URG RST flags as observed (Darwin set-but-unreported)",
        urgRst.flags == SA_RST_OBSERVED, urgRst.toString());
    check("URG RST mask empty", urgRst.maskEmpty == 1, urgRst.toString());

    check("install URG DFL returns RST (uninstall via public API)",
        PosixSignalOps.install(SIGURG, DFL) == RST, "wrong prior");
    check("URG disposition DFL again",
        getDisposition(SIGURG).kind == PosixSignalOps.KIND_DFL, "still installed");

    check("install WINCH RST returns DFL",
        PosixSignalOps.install(SIGWINCH, RST) == DFL, "wrong prior");
    Disp winchRst = getDisposition(SIGWINCH);
    check("WINCH disposition TRAMP",
        winchRst.kind == PosixSignalOps.KIND_TRAMP, winchRst.toString());
    check("WINCH RST flags as observed (Darwin set-but-unreported)",
        winchRst.flags == SA_RST_OBSERVED, winchRst.toString());
    check("install WINCH HAN returns RST",
        PosixSignalOps.install(SIGWINCH, HAN) == RST, "wrong prior");
    check("WINCH HAN flags SA_SIGINFO",
        getDisposition(SIGWINCH).flags == SA_SIGINFO, "wrong flags");
    check("install WINCH IGN returns HAN",
        PosixSignalOps.install(SIGWINCH, IGN) == HAN, "wrong prior");
    check("install WINCH DFL returns IGN",
        PosixSignalOps.install(SIGWINCH, DFL) == IGN, "wrong prior");
    check("store WINCH DFL", SignalHandlerStore.priorSpi(SIGWINCH) == DFL, "not recorded");

    check("no install failure recorded yet",
        PosixSignalOps.lastInstallError() == null,
        String.valueOf(PosixSignalOps.lastInstallError()));
    check("lostEagain zero without delivery", PosixSignalOps.lostEagain() == 0, "drops?");
    check("lostError zero without delivery", PosixSignalOps.lostError() == 0, "errors?");
  }

  private static void phaseErrPaths() {
    int nsig = SignalHandlerStore.nsig();
    Disp intBefore = getDisposition(SIGINT);
    byte[] maskBefore = PosixSignalOps.maskSnapshot();

    check("install sig 0 returns ERR", PosixSignalOps.install(0, DFL) == ERR, "not ERR");
    check("range reason recorded",
        PosixSignalOps.lastInstallError() != null
            && PosixSignalOps.lastInstallError().contains("out of range"),
        String.valueOf(PosixSignalOps.lastInstallError()));
    check("install sig -1 returns ERR", PosixSignalOps.install(-1, DFL) == ERR, "not ERR");
    check("install sig nsig returns ERR",
        PosixSignalOps.install(nsig, DFL) == ERR, "not ERR");

    check("install KILL IGN returns ERR (kernel refuses)",
        PosixSignalOps.install(SIGKILL, IGN) == ERR, "not ERR");
    check("C-errno reason recorded",
        PosixSignalOps.lastInstallError() != null
            && PosixSignalOps.lastInstallError().contains("C errno"),
        String.valueOf(PosixSignalOps.lastInstallError()));
    check("KILL store still DFL", SignalHandlerStore.priorSpi(SIGKILL) == DFL, "recorded");
    check("mask unchanged after KILL ERR (restore-on-failure)",
        Arrays.equals(PosixSignalOps.maskSnapshot(), maskBefore), "block leaked");
    check("install STOP DFL returns ERR (kernel refuses)",
        PosixSignalOps.install(SIGSTOP, DFL) == ERR, "not ERR");
    check("STOP store still DFL", SignalHandlerStore.priorSpi(SIGSTOP) == DFL, "recorded");

    expectRefused("install bad spi 42", () -> PosixSignalOps.install(SIGURG, 42));
    expectRefused("install bad spi 0", () -> PosixSignalOps.install(SIGURG, 0));
    expectRefused("install bad spi -6", () -> PosixSignalOps.install(SIGURG, -6));
    check("URG disposition still DFL after bad-spi",
        getDisposition(SIGURG).kind == PosixSignalOps.KIND_DFL, "host touched");
    check("INT disposition unchanged at phase end",
        getDisposition(SIGINT).sameAs(intBefore), "host touched");
    check("mask unchanged at phase end",
        Arrays.equals(PosixSignalOps.maskSnapshot(), maskBefore), "mask touched");
  }

  /**
   * Deterministic injected-failure probe for exactly the
   * installed-but-restore-failed branch: arm the one-shot, install HAN on
   * the URG scratch signal through the public API, and prove record-while-
   * ERR in pinned native order (store holds the installed SPI, disposition
   * installed, mask unchanged, one-shot consumed). NO host signal delivery
   * of any kind. Ends with URG store and disposition DFL, as entered.
   */
  private static void phaseInstalledRestoreFail() {
    byte[] maskBefore = PosixSignalOps.maskSnapshot();
    armInjectRestoreFail();
    check("installed-restore-fail install returns ERR",
        PosixSignalOps.install(SIGURG, HAN) == ERR, "not ERR");
    String reason = PosixSignalOps.lastInstallError();
    check("reason names the installed fact",
        reason != null && reason.contains("INSTALLED"), String.valueOf(reason));
    check("reason carries the pinned C errno",
        reason != null && reason.contains("C errno=" + EINVAL), String.valueOf(reason));
    check("store records HAN (pinned order)",
        SignalHandlerStore.priorSpi(SIGURG) == HAN, "unrecorded");
    check("disposition TRAMP (installed)",
        getDisposition(SIGURG).kind == PosixSignalOps.KIND_TRAMP, "not installed");
    check("mask unchanged (real restore ran)",
        Arrays.equals(PosixSignalOps.maskSnapshot(), maskBefore), "mask touched");
    check("one-shot consumed: reinstall RST returns HAN",
        PosixSignalOps.install(SIGURG, RST) == HAN, "wrong prior");
    check("install URG DFL returns RST (probe cleanup)",
        PosixSignalOps.install(SIGURG, DFL) == RST, "wrong prior");
    check("URG disposition DFL after probe",
        getDisposition(SIGURG).kind == PosixSignalOps.KIND_DFL, "dirty");
    check("store URG DFL after probe",
        SignalHandlerStore.priorSpi(SIGURG) == DFL, "dirty");
  }

  private static void phasePipe() {
    int rfd = PosixSignalOps.pipeReadFd();
    int wfd = PosixSignalOps.pipeWriteFd();
    check("read fd valid", rfd >= 0, "rfd=" + rfd);
    check("write fd valid", wfd >= 0, "wfd=" + wfd);
    check("fds distinct", rfd != wfd, "rfd=" + rfd + " wfd=" + wfd);
    check("pipeReadFd stable while open", PosixSignalOps.pipeReadFd() == rfd, "reopened");
    savedRfd = rfd;
    savedWfd = wfd;

    byte[] msg = "sig1".getBytes(StandardCharsets.US_ASCII);
    check("synthetic write 4", writeBytes(wfd, msg) == 4, "rc/errno=" + lastErrno);
    check("synthetic roundtrip content",
        Arrays.equals(readN(rfd, 4), msg), "bytes differ");

    int count = 0;
    int fillErr = 0;
    while (count < FILL_CAP) {
      long rc = writeOne(wfd, (byte) (count & 0xFF));
      if (rc == 1) {
        count++;
      } else if (rc == -1) {
        fillErr = lastErrno;
        break;
      } else {
        break;
      }
    }
    System.out.println("pipe capacity observed: " + count + " bytes, fill errno=" + fillErr);
    check("fill stopped by an error (never the cap)",
        count < FILL_CAP && fillErr != 0, "count=" + count);
    check("fill errno is EAGAIN (nonblocking overflow)",
        fillErr == EAGAIN, "errno=" + fillErr + " want " + EAGAIN);
    check("fill wrote bytes", count > 0, "count=0");
    byte[] drained = readN(rfd, count);
    boolean pattern = drained.length == count;
    for (int i = 0; pattern && i < drained.length; i++) {
      pattern = drained[i] == (byte) (i & 0xFF);
    }
    check("drain exact count and pattern", pattern, "drained=" + drained.length);
    check("synthetic overflow leaves async counters zero",
        PosixSignalOps.lostEagain() == 0 && PosixSignalOps.lostError() == 0, "async drop?");
  }

  private static void phaseReinstalls() {
    check("install URG HAN returns DFL",
        PosixSignalOps.install(SIGURG, HAN) == DFL, "wrong prior");
    check("same read fd across reinstall",
        PosixSignalOps.pipeReadFd() == savedRfd, "fd replaced");
    check("same write fd across reinstall",
        PosixSignalOps.pipeWriteFd() == savedWfd, "fd replaced");
    check("install URG RST returns HAN",
        PosixSignalOps.install(SIGURG, RST) == HAN, "wrong prior");
    check("same fds across second reinstall",
        PosixSignalOps.pipeReadFd() == savedRfd && PosixSignalOps.pipeWriteFd() == savedWfd,
        "fd replaced");
    check("install URG IGN returns RST",
        PosixSignalOps.install(SIGURG, IGN) == RST, "wrong prior");
    check("install URG DFL returns IGN",
        PosixSignalOps.install(SIGURG, DFL) == IGN, "wrong prior");
    check("URG disposition DFL",
        getDisposition(SIGURG).kind == PosixSignalOps.KIND_DFL, "still installed");
    check("install WINCH RST returns DFL",
        PosixSignalOps.install(SIGWINCH, RST) == DFL, "wrong prior");
    check("same fds on other signal",
        PosixSignalOps.pipeReadFd() == savedRfd && PosixSignalOps.pipeWriteFd() == savedWfd,
        "fd replaced");
    check("install WINCH DFL returns RST",
        PosixSignalOps.install(SIGWINCH, DFL) == RST, "wrong prior");
  }

  private static void phaseDetach() {
    check("not detached before close", !PosixSignalOps.isDetached(), "latched");
    PosixSignalOps.close();
    check("detached after close", PosixSignalOps.isDetached(), "not latched");
    PosixSignalOps.close();
    PosixSignalOps.close();
    check("detach idempotent", PosixSignalOps.isDetached(), "unlatchable?!");
    expectRefused("pipeReadFd after detach", () -> PosixSignalOps.pipeReadFd());
    expectRefused("pipeWriteFd after detach", () -> PosixSignalOps.pipeWriteFd());

    check("post-detach install URG IGN returns DFL",
        PosixSignalOps.install(SIGURG, IGN) == DFL, "reinstall disabled?!");
    check("post-detach disposition IGN",
        getDisposition(SIGURG).kind == PosixSignalOps.KIND_IGN, "not installed");
    check("post-detach install URG DFL returns IGN",
        PosixSignalOps.install(SIGURG, DFL) == IGN, "wrong prior");
    check("post-detach install URG HAN returns DFL (same live pipe)",
        PosixSignalOps.install(SIGURG, HAN) == DFL, "handler reinstall disabled?!");
    check("post-detach disposition TRAMP",
        getDisposition(SIGURG).kind == PosixSignalOps.KIND_TRAMP, "not installed");
    check("post-detach install URG DFL returns HAN",
        PosixSignalOps.install(SIGURG, DFL) == HAN, "wrong prior");

    // Late-write safety through the CAPTURED fds (accessors refuse now):
    // the live pipe absorbs writes; a full pipe reports EAGAIN loudly.
    check("late synthetic write absorbed",
        writeOne(savedWfd, (byte) 0xA5) == 1, "rc/errno=" + lastErrno);
    check("late byte readable back",
        Arrays.equals(readN(savedRfd, 1), new byte[] {(byte) 0xA5}), "bytes differ");
    int count = 0;
    int fillErr = 0;
    while (count < FILL_CAP) {
      long rc = writeOne(savedWfd, (byte) (count & 0xFF));
      if (rc == 1) {
        count++;
      } else if (rc == -1) {
        fillErr = lastErrno;
        break;
      } else {
        break;
      }
    }
    check("late fill stops at EAGAIN (loud, safe)",
        count < FILL_CAP && fillErr == EAGAIN, "count=" + count + " errno=" + fillErr);
    byte[] drained = readN(savedRfd, count);
    check("late drain exact", drained.length == count, "drained=" + drained.length);
  }

  /** Best-effort end-of-run restore: exact dispositions back, store DFL, detached. */
  private static void bestEffortRestore() {
    if (!PosixSignalOps.isNativeProfile()) {
      try {
        PosixSignalOps.close();
        check("detach latch set on early exit", PosixSignalOps.isDetached(), "not latched");
      } catch (Throwable t) {
        check("detach latch set on early exit", false, String.valueOf(t));
      }
      return;
    }
    if (savedUrg != null) {
      try {
        PosixSignalOps.restoreDisposition(SIGURG, savedUrg.kind, savedUrg.flags);
        Disp now = getDisposition(SIGURG);
        check("restore URG exact (zero lasting effect)", now.sameAs(savedUrg), now.toString());
      } catch (Throwable t) {
        check("restore URG exact (zero lasting effect)", false, String.valueOf(t));
      }
    }
    if (savedWinch != null) {
      try {
        PosixSignalOps.restoreDisposition(SIGWINCH, savedWinch.kind, savedWinch.flags);
        Disp now = getDisposition(SIGWINCH);
        check("restore WINCH exact (zero lasting effect)",
            now.sameAs(savedWinch), now.toString());
      } catch (Throwable t) {
        check("restore WINCH exact (zero lasting effect)", false, String.valueOf(t));
      }
    }
    try {
      if (SignalHandlerStore.priorSpi(SIGURG) != DFL) {
        PosixSignalOps.install(SIGURG, DFL);
      }
      if (SignalHandlerStore.priorSpi(SIGWINCH) != DFL) {
        PosixSignalOps.install(SIGWINCH, DFL);
      }
      check("store ends DFL on scratch signals",
          SignalHandlerStore.priorSpi(SIGURG) == DFL
              && SignalHandlerStore.priorSpi(SIGWINCH) == DFL,
          "store dirty");
    } catch (Throwable t) {
      check("store ends DFL on scratch signals", false, String.valueOf(t));
    }
    try {
      PosixSignalOps.close();
      check("final close idempotent", PosixSignalOps.isDetached(), "not latched");
    } catch (Throwable t) {
      check("final close idempotent", false, String.valueOf(t));
    }
    try {
      check("async counters zero at end (never delivered)",
          PosixSignalOps.lostEagain() == 0 && PosixSignalOps.lostError() == 0, "async drop?");
    } catch (Throwable t) {
      check("async counters zero at end (never delivered)", false, String.valueOf(t));
    }
  }
}
