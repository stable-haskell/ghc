// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * Owned-child scratch-signal acceptance for the signal-install facade (Goal
 * 0028 signalinstall-native slice).
 *
 * <p>Proves the pinned {@code stg_sig_install} call shape through the frozen
 * facade entry {@link SignalInstallOps#installNullMask} — the ONLY install
 * entry called here — on a per-OS scratch signal that is never {@code
 * SIGKILL}/{@code SIGSTOP} and never the pinned SIGINT: the default scratch
 * is the SIGURG-class spare (16 Darwin FACT, verified on this host via
 * {@code kill -l}; 23 Linux RECORDED from POSIX/glibc, unverified here),
 * within the pinned {@code 1..nsig()-1} range (Darwin {@code nsig()=32}
 * SDK-observed, Linux {@code nsig()=65} glibc-recorded, both per {@link
 * SignalHandlerStore}; anything else refuses). An explicit decimal signo
 * may be passed as the single argv element; it is validated BEFORE any
 * native contact (range, then the unsettable {@code SIGKILL}=9 both
 * profiles / {@code SIGSTOP}=17 Darwin FACT, 19 Linux RECORDED exclusion),
 * so argv negatives run with no library and no native access.
 *
 * <p>Flow: parse argv, {@link NativeBootstrap#selectSignalNative} (which
 * also selects {@link SignalIngressDrain} — selection ONLY, never drained
 * here: no polling is invented; the drain runs on the pinned owner at safe
 * points, integrator-owned), record provenance, read-only {@code -Xrs}
 * evidence (SIGINT observed DFL, never touched), save the scratch
 * disposition, install {@code STG_SIG_RST} via the facade (the pinned
 * {@code (2,-5,NULL)} shape from {@code SigInstallOk.jstg.json} — {@code
 * ccall unsafe static is_function
 * stg_sig_install(int32,int32,addr,void)->int32} — replayed on the scratch
 * signal), assert the facade prior-SPI result ({@code STG_SIG_DFL} on the
 * fresh install) and the armed readback, then restore the exact prior
 * disposition (OS side via {@link PosixSignalOps#restoreDisposition} plus
 * the logical SPI re-recorded via {@link SignalHandlerStore#record}) and
 * verify it. Restore runs in a {@code finally}, even on assertion
 * failure. No close/fd/pipe accessor is called here (beyond the install
 * path's own qualified pipe use inside the facility); no Java signal
 * substitute ({@code sun.misc.Signal}, {@code Signal.handle}) exists in
 * this file.
 *
 * <p>ABSOLUTELY NO real signal delivery happens here: no {@code kill}, no
 * {@code raise}, no self-delivery. RST one-shot arming is delivery-proven
 * only by the signaldeliv slice (owned children); this child installs,
 * observes, and restores.
 *
 * <p>Protocol: the final stdout line is the byte-exact status line {@code
 * SIGINSTALL-NATIVE sig=<s> prior=<p> restored=<0|1> failures=<n>} built
 * by {@link #statusLine}, which the parent ({@link
 * SignalInstallNativeCheck}) asserts byte-for-byte. Refusal paths (bad
 * argv) print the loud {@code REFUSED} and exit 1 with NO status line.
 * Exits 0 only when every in-child check passed and restore verified.
 *
 * <p>OWNED CHILD ONLY: the parent spawns this JVM with {@code -Xrs},
 * {@code -Xmx1g}, {@code --enable-native-access=ALL-UNNAMED}, and {@code
 * -Dghcjvm.posi.lib=<staged lib>} and reaps it bounded. Proof runs are
 * QUEUED behind the integrator heavy window and the staged lib build.
 */
public final class SignalInstallNativeChild {
  private SignalInstallNativeChild() {}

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

  private static final boolean DARWIN =
      System.getProperty("os.name", "").startsWith("Mac");

  /** Pinned SIGINT (2 on both profiles); observed read-only, never installed here. */
  static final int SIGINT = 2;

  /** Unsettable (9 on both profiles, POSIX): the kernel refuses {@code sigaction}. */
  static final int SIGKILL = 9;

  /**
   * Unsettable: 17 Darwin FACT (verified on this host via {@code kill -l}),
   * 19 Linux RECORDED (POSIX/glibc, unverified here).
   */
  static final int SIGSTOP = DARWIN ? 17 : 19;

  /**
   * Default scratch spare, SIGURG-class: 16 Darwin FACT (verified on this
   * host via {@code kill -l}), 23 Linux RECORDED (POSIX/glibc, unverified
   * here). Same spare as {@code PosixSignalNativeCheck}.
   */
  static final int SCRATCH_URG = DARWIN ? 16 : 23;

  private static final int DFL = SignalHandlerStore.STG_SIG_DFL;
  private static final int RST = SignalHandlerStore.STG_SIG_RST;

  /** Status-line tag: the final stdout line starts with this tag plus a space. */
  static final String STATUS_TAG = "SIGINSTALL-NATIVE";

  /** The default scratch signo (the SIGURG-class spare for this OS). */
  static int defaultScratch() {
    return SCRATCH_URG;
  }

  /** True for the kernel-unsettable signi ({@code SIGKILL}/{@code SIGSTOP}). */
  static boolean isUnsettable(int sig) {
    return sig == SIGKILL || sig == SIGSTOP;
  }

  /**
   * Parses the child argv to a scratch signo: no args selects {@link
   * #defaultScratch}; one decimal arg selects it after range ({@code
   * 1..nsig()-1}) and unsettable validation. Pure Java: no native contact,
   * so argv negatives run with no library and no native access.
   *
   * @throws IllegalStateException with a {@code REFUSED} prefix on any bad shape
   */
  static int parseScratch(String[] args) {
    if (args == null || args.length == 0) {
      return defaultScratch();
    }
    if (args.length != 1) {
      throw new IllegalStateException(
          "REFUSED: SignalInstallNativeChild takes at most one argv element"
              + " (a decimal scratch signo); got " + args.length);
    }
    int sig;
    try {
      sig = Integer.parseInt(args[0]);
    } catch (NumberFormatException e) {
      throw new IllegalStateException(
          "REFUSED: SignalInstallNativeChild scratch signo is not decimal: '" + args[0] + "'");
    }
    int bound = SignalHandlerStore.nsig();
    if (sig < 1 || sig >= bound) {
      throw new IllegalStateException(
          "REFUSED: SignalInstallNativeChild scratch signo " + sig
              + " outside 1.." + (bound - 1) + " (nsig()=" + bound + ")");
    }
    if (isUnsettable(sig)) {
      throw new IllegalStateException(
          "REFUSED: SignalInstallNativeChild scratch signo " + sig
              + " is unsettable (SIGKILL/SIGSTOP); refusing");
    }
    return sig;
  }

  /**
   * The byte-exact status line the parent asserts: {@code SIGINSTALL-NATIVE
   * sig=<s> prior=<p> restored=<0|1> failures=<n>}. The parent builds its
   * expectation with this same method, so the protocol cannot drift.
   */
  static String statusLine(int sig, long prior, boolean restored, int failures) {
    return STATUS_TAG
        + " sig=" + sig
        + " prior=" + prior
        + " restored=" + (restored ? 1 : 0)
        + " failures=" + failures;
  }

  /**
   * Restore-equality over {@code describe()} triples ({@code {kind, flags,
   * maskEmpty}}). Pure: the selftest covers it with canned triples.
   */
  static boolean sameDisp(int[] saved, int[] current) {
    if (saved == null || current == null || saved.length != 3 || current.length != 3) {
      return false;
    }
    return saved[0] == current[0] && saved[1] == current[1] && saved[2] == current[2];
  }

  /** Scratch state saved before install; consumed by the {@code finally} restore. */
  private static int[] savedDisp;

  /** Logical SPI observed before install (re-recorded by the restore). */
  private static int logicalBefore = DFL;

  public static void main(String[] args) {
    int sig;
    try {
      sig = parseScratch(args);
    } catch (IllegalStateException e) {
      System.out.println(String.valueOf(e.getMessage()));
      System.exit(1);
      return;
    }
    System.out.println(
        "scratch sig=" + sig + " (nsig()=" + SignalHandlerStore.nsig()
            + "; SIGKILL/SIGSTOP excluded; SIGINT untouched)");
    long facadePrior = 0;
    boolean havePrior = false;
    boolean restored = false;
    try {
      // Full native selection first: selectSignalNative now also runs the
      // SignalTerminal lane, which refuses without the proven PosixTermOps
      // provider from selectNative (same order as JarMain/Main production
      // startup and the SignalBoundary children).
      NativeBootstrap.selectNative();
      NativeBootstrap.selectSignalNative();
      check("signal profile selected", NativeBootstrap.isSignalSelected(),
          "selector returned with the signal profile unselected?!");
      System.out.println("bound libraries: " + PosixSignalOps.boundLibrary());

      // -Xrs ownership evidence, read-only: the program must own SIGINT
      // fully at entry (a stock launcher shows JVM-owned instead).
      int[] entry = PosixSignalOps.describe(SIGINT);
      System.out.println("observed SIGINT at entry (read-only): kind=" + entry[0]
          + " flags=" + entry[1] + " maskEmpty=" + entry[2]);
      check("SIGINT DFL at entry (-Xrs: program owns SIGINT fully)",
          entry[0] == PosixSignalOps.KIND_DFL,
          "kind=" + entry[0] + " (stock launcher shows JVM-owned; rerun with -Xrs)");

      savedDisp = PosixSignalOps.describe(sig);
      check("scratch DFL at entry",
          savedDisp[0] == PosixSignalOps.KIND_DFL, describeText(savedDisp));
      check("scratch mask empty at entry", savedDisp[2] == 1, describeText(savedDisp));
      logicalBefore = SignalHandlerStore.priorSpi(sig);
      check("logical SPI DFL before install",
          logicalBefore == DFL, "logicalBefore=" + logicalBefore);

      // THE facade call (the pinned (sig,-5,NULL) shape): the only install
      // entry used in this file.
      facadePrior =
          SignalInstallOps.installNullMask((long) sig, (long) RST, Addr.nullAddr());
      havePrior = true;
      check("facade prior is the pre-install logical SPI (DFL on fresh install)",
          facadePrior == (long) logicalBefore,
          "prior=" + facadePrior + " logicalBefore=" + logicalBefore
              + " lastInstallError=" + PosixSignalOps.lastInstallError());
      int[] armed = PosixSignalOps.describe(sig);
      check("scratch TRAMP after RST install",
          armed[0] == PosixSignalOps.KIND_TRAMP, describeText(armed));
      check("scratch mask empty after install", armed[2] == 1, describeText(armed));
      System.out.println("armed flags evidence (recorded, not gated): " + armed[1]);
    } catch (Throwable t) {
      check("no unexpected throwable", false, String.valueOf(t));
    } finally {
      restored = bestEffortRestore(sig);
    }
    System.out.println(
        "SignalInstallNativeChild: " + passed + " passed, " + FAILURES.size() + " failed");
    System.out.println(statusLine(sig, havePrior ? facadePrior : 0, restored, FAILURES.size()));
    if (!FAILURES.isEmpty() || !restored) {
      System.exit(1);
    }
  }

  private static String describeText(int[] disp) {
    return "kind=" + disp[0] + " flags=" + disp[1] + " maskEmpty=" + disp[2];
  }

  /**
   * Restores the exact prior disposition: the OS side via {@link
   * PosixSignalOps#restoreDisposition} plus the logical SPI re-recorded
   * via {@link SignalHandlerStore#record}, then verifies both. Runs even
   * when the install leg failed (nothing installed means nothing to
   * restore, reported loudly as unverified).
   *
   * @return true only when the scratch disposition verifies exact at exit
   */
  private static boolean bestEffortRestore(int sig) {
    if (savedDisp == null) {
      check("restore verified", false, "nothing was saved (install leg never ran)");
      return false;
    }
    try {
      PosixSignalOps.restoreDisposition(sig, savedDisp[0], savedDisp[1]);
      SignalHandlerStore.record(sig, logicalBefore);
      int[] current = PosixSignalOps.describe(sig);
      boolean osExact = sameDisp(savedDisp, current);
      check("scratch OS disposition restored exact", osExact,
          "saved={" + describeText(savedDisp) + "} current={" + describeText(current) + "}");
      int logicalAfter = SignalHandlerStore.priorSpi(sig);
      boolean logicalExact = logicalAfter == logicalBefore;
      check("scratch logical SPI restored", logicalExact,
          "logicalAfter=" + logicalAfter + " logicalBefore=" + logicalBefore);
      return osExact && logicalExact;
    } catch (Throwable t) {
      check("restore verified", false, String.valueOf(t));
      return false;
    }
  }
}
