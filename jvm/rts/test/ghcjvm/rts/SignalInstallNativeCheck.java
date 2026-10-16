// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.io.InputStream;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.TimeUnit;

/**
 * Bounded native acceptance for the signal-install facade (Goal 0028
 * signalinstall-native slice): the pinned {@code stg_sig_install} call
 * shape executed for real on a scratch signal through the frozen {@link
 * SignalInstallOps#installNullMask} entry, with exact save/restore.
 *
 * <p>Foreign-row reference (the actual compiled-Haskell row this proves the
 * shape of): {@code SigInstallOk.jstg.json} ({@code
 * jvm/compiler/test/ghcjvm/compiler/fixtures/posix-signal/}) carries
 * {@code ccall unsafe static is_function
 * stg_sig_install(int32,int32,addr,void)->int32} applied to {@code (sig,
 * spi, null-addr, void#)}, pinned at the observed site {@code
 * (2,-5,NULL)} (SIGINT, {@code STG_SIG_RST}, NULL mask). The native leg
 * below replays exactly that shape — same facade entry, same RST SPI, same
 * NULL mask — on the per-OS scratch spare, and never touches the SIGINT
 * disposition. STAGED (explicitly, not stubbed): a JVM-driven leg that
 * executes the compiled {@code SigInstallOk} entry itself through the
 * foreign row. That leg needs the Admission/Codegen row plus loader wiring
 * this lane does not own (integrator-staged; the facade javadoc names the
 * same boundary), and no new framework is invented here to fake it.
 *
 * <p>THIS CHECK ITSELF never touches signals, dispositions, or native
 * code: it runs pure selftest legs, then spawns one owned child JVM ({@link
 * SignalInstallNativeChild}) and reads its bytes. The child does the
 * selecting, installing, asserting, and restoring. The parent asserts the
 * child protocol byte-for-byte: completes, exit 0, zero in-child
 * failures, the byte-exact status line, and empty stderr.
 *
 * <p>Legs, in order. (1) Pure selftest — always runs, no library, no
 * native access, no spawn: facade pure-profile refusal on the pinned
 * scratch shape (proving validation passed and the refusal came from the
 * profile), restore-equality unit logic over canned {@code describe()}
 * triples, child argv/validation negatives, and status-line
 * build/extract goldens over canned bytes. (2) Native leg — resolves the
 * staged library through the pre-wiring seam (system property {@code
 * -Dghcjvm.posi.lib}, else the {@code GHCJVM_POSI_LIB} environment
 * fallback; property wins) and LOUDLY REFUSES — naming the missing staged
 * lib — when neither is set: never a silent skip, never a spoofed pass.
 * With the seam set it spawns the owned child with the established flags
 * ({@code -Xrs}, {@code -Xmx1g}, {@code
 * --enable-native-access=ALL-UNNAMED}, the forwarded {@code
 * -Dghcjvm.posi.lib}, explicit scratch-signo argv) and reaps it bounded
 * (120 s internal wait with forcible destroy on stall, plus the outer
 * {@code timeout} route below; stdout and stderr captured on SEPARATE
 * streams with a daemon stderr drain from process start, so a full stderr
 * pipe can never wedge the child).
 *
 * <p>QUEUED NATIVE COMMAND (exact; DO NOT run until both deps release):
 *
 * <pre>
 *   timeout 300 "$JAVA_HOME/bin/java" -Xmx1g \
 *     -Dghcjvm.posi.lib=&lt;staged-libposixsignal&gt; \
 *     -cp "$BUILD_ROOT/jvm/rts:$BUILD_ROOT/jvm/rts-test" \
 *     ghcjvm.rts.SignalInstallNativeCheck
 * </pre>
 *
 * <p>Queued deps (both integrator-owned): (1) the integrator main4 heavy
 * window release; (2) the built {@code libposixsignal} plus the staged
 * driver wiring {@code -Dghcjvm.posi.lib} (fixed installed path with
 * hash/provenance). Until then this check is constructed, compiled, and
 * selftested — never natively run.
 *
 * <p>Run now (pure only): {@code java -Xmx1g -cp <rts>:<rts-test>
 * ghcjvm.rts.SignalInstallNativeCheck selftest}. No {@code
 * --enable-native-access}, no {@code -Dghcjvm.posi.lib}: the pure profile
 * is the point. Default argv (no args) runs the selftest plus the native
 * leg. Exits nonzero on any failure.
 */
public final class SignalInstallNativeCheck {
  private SignalInstallNativeCheck() {}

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

  /** Bounded wait per owned child (blocking wait, never a spin). */
  private static final long CHILD_TIMEOUT_SECONDS = 120;

  private static final String CHILD_MAIN = "ghcjvm.rts.SignalInstallNativeChild";

  /** Environment fallback for the pre-wiring library seam (property wins). */
  static final String ENV_LIB = "GHCJVM_POSI_LIB";

  /** A reaped owned child: exit value plus captured bytes. */
  private static final class Reaped {
    final boolean completed;
    final int exit;
    final String out;
    final byte[] err;

    Reaped(boolean completed, int exit, String out, byte[] err) {
      this.completed = completed;
      this.exit = exit;
      this.out = out;
      this.err = err;
    }
  }

  public static void main(String[] args) {
    if (args.length == 1 && args[0].equals("selftest")) {
      selftest();
      report("selftest");
      return;
    }
    if (args.length != 0) {
      System.out.println(
          "REFUSED: SignalInstallNativeCheck takes no argv (or exactly 'selftest');"
              + " got " + args.length + " element(s)");
      System.out.println("SignalInstallNativeCheck: 0 passed, 1 failed");
      System.exit(1);
      return;
    }
    selftest();
    nativeLeg();
    report("full");
  }

  private static void report(String mode) {
    System.out.println(
        "SignalInstallNativeCheck[" + mode + "]: " + passed + " passed, "
            + FAILURES.size() + " failed");
    if (!FAILURES.isEmpty()) {
      System.out.println("failures: " + FAILURES);
      System.exit(1);
    }
  }

  // ---------------- pure selftest (no library, no native access, no spawn) ----------------

  private static void selftest() {
    pureRefusal();
    restoreUnitLogic();
    argvNegatives();
    protocolParsing();
  }

  /**
   * Asserts {@code r} passes facade validation and refuses in the
   * delegate's pure profile (the refusal names the native profile,
   * proving validation passed and the refusal came from the profile, not
   * the shape).
   */
  private static void expectPureProfileRefused(String name, Runnable r) {
    try {
      r.run();
      check(name, false, "expected pure-profile REFUSED, returned normally");
    } catch (IllegalStateException e) {
      String msg = e.getMessage();
      boolean ok =
          msg != null && msg.startsWith("REFUSED") && msg.contains("native profile");
      check(name, ok, "wrong refusal: " + msg);
    } catch (Throwable t) {
      check(name, false, "wrong throwable: " + t);
    }
  }

  /** Asserts {@code r} throws a loud {@code REFUSED} naming {@code hint}. */
  private static void expectRefused(String name, Runnable r, String hint) {
    try {
      r.run();
      check(name, false, "expected REFUSED, returned normally");
    } catch (IllegalStateException e) {
      String msg = e.getMessage();
      boolean ok = msg != null && msg.startsWith("REFUSED") && msg.contains(hint);
      check(name, ok, "wrong refusal: " + msg);
    } catch (Throwable t) {
      check(name, false, "wrong throwable: " + t);
    }
  }

  private static void pureRefusal() {
    check("selftest.pure.parent-unselected", !NativeBootstrap.isSignalSelected(),
        "parent must never select the signal profile");
    expectPureProfileRefused(
        "selftest.pure.pinned-scratch-shape",
        () -> SignalInstallOps.installNullMask(
            (long) SignalInstallNativeChild.defaultScratch(),
            (long) SignalHandlerStore.STG_SIG_RST,
            Addr.nullAddr()));
  }

  private static void restoreUnitLogic() {
    check("selftest.restore.equal",
        SignalInstallNativeChild.sameDisp(new int[] {0, 0, 1}, new int[] {0, 0, 1}), "equal?!");
    check("selftest.restore.kind-differs",
        !SignalInstallNativeChild.sameDisp(new int[] {0, 0, 1}, new int[] {2, 0, 1}),
        "kind change missed");
    check("selftest.restore.flags-differ",
        !SignalInstallNativeChild.sameDisp(new int[] {0, 0, 1}, new int[] {0, 64, 1}),
        "flags change missed");
    check("selftest.restore.mask-differs",
        !SignalInstallNativeChild.sameDisp(new int[] {0, 0, 1}, new int[] {0, 0, 0}),
        "mask change missed");
    check("selftest.restore.null-saved",
        !SignalInstallNativeChild.sameDisp(null, new int[] {0, 0, 1}), "null counts?!");
    check("selftest.restore.short-triple",
        !SignalInstallNativeChild.sameDisp(new int[] {0, 0}, new int[] {0, 0, 1}),
        "short triple counts?!");
    check("selftest.restore.builder-golden",
        SignalInstallNativeChild.statusLine(16, -1L, true, 0)
            .equals("SIGINSTALL-NATIVE sig=16 prior=-1 restored=1 failures=0"),
        SignalInstallNativeChild.statusLine(16, -1L, true, 0));
    check("selftest.restore.builder-failure-shape",
        SignalInstallNativeChild.statusLine(23, -3L, false, 2)
            .equals("SIGINSTALL-NATIVE sig=23 prior=-3 restored=0 failures=2"),
        SignalInstallNativeChild.statusLine(23, -3L, false, 2));
  }

  private static void argvNegatives() {
    int dflt = SignalInstallNativeChild.defaultScratch();
    check("selftest.argv.null-selects-default",
        SignalInstallNativeChild.parseScratch(null) == dflt, "not default");
    check("selftest.argv.empty-selects-default",
        SignalInstallNativeChild.parseScratch(new String[0]) == dflt, "not default");
    check("selftest.argv.decimal-roundtrip",
        SignalInstallNativeChild.parseScratch(new String[] {Integer.toString(dflt)}) == dflt,
        "roundtrip failed");
    expectRefused("selftest.argv.arity",
        () -> SignalInstallNativeChild.parseScratch(new String[] {"16", "28"}), "one argv");
    expectRefused("selftest.argv.non-decimal",
        () -> SignalInstallNativeChild.parseScratch(new String[] {"urg"}), "decimal");
    expectRefused("selftest.argv.zero",
        () -> SignalInstallNativeChild.parseScratch(new String[] {"0"}), "outside 1..");
    int bound = SignalHandlerStore.nsig();
    expectRefused("selftest.argv.nsig",
        () -> SignalInstallNativeChild.parseScratch(new String[] {Integer.toString(bound)}),
        "outside 1..");
    expectRefused("selftest.argv.huge",
        () -> SignalInstallNativeChild.parseScratch(new String[] {"999"}), "outside 1..");
    expectRefused("selftest.argv.sigkill",
        () -> SignalInstallNativeChild.parseScratch(
            new String[] {Integer.toString(SignalInstallNativeChild.SIGKILL)}),
        "unsettable");
    expectRefused("selftest.argv.sigstop",
        () -> SignalInstallNativeChild.parseScratch(
            new String[] {Integer.toString(SignalInstallNativeChild.SIGSTOP)}),
        "unsettable");
  }

  private static void protocolParsing() {
    int sig = SignalInstallNativeChild.defaultScratch();
    String want = expectedStatusLine(sig);
    String canned =
        "ok scratch DFL at entry\n"
            + "SignalInstallNativeChild: 9 passed, 0 failed\n"
            + want + "\n";
    check("selftest.protocol.extract-canned", want.equals(extractStatusLine(canned)),
        "got <" + extractStatusLine(canned) + ">");
    check("selftest.protocol.missing-marker", extractStatusLine("ok x\nno marker\n") == null,
        "phantom marker?!");
    check("selftest.protocol.empty", extractStatusLine("") == null, "phantom marker?!");
    check("selftest.protocol.duplicate-refused",
        extractStatusLine(want + "\n" + want + "\n") == null, "ambiguous accepted?!");
    check("selftest.protocol.wrong-prior-mismatches",
        !want.equals(extractStatusLine(
            SignalInstallNativeChild.statusLine(sig, -3L, true, 0) + "\n")),
        "ERR prior accepted?!");
    check("selftest.protocol.unrestored-mismatches",
        !want.equals(extractStatusLine(
            SignalInstallNativeChild.statusLine(sig, -1L, false, 0) + "\n")),
        "unrestored accepted?!");
  }

  /**
   * Extracts the child status line from captured stdout: the single line
   * starting with the status tag. Returns null when the marker is missing
   * or ambiguous (never a guess). Pure: covered with canned bytes above.
   */
  static String extractStatusLine(String stdout) {
    String found = null;
    for (String line : stdout.split("\n", -1)) {
      if (line.startsWith(SignalInstallNativeChild.STATUS_TAG + " ")) {
        if (found != null) {
          return null;
        }
        found = line;
      }
    }
    return found;
  }

  /** The byte-exact status line the owned child must emit on success. */
  static String expectedStatusLine(int sig) {
    return SignalInstallNativeChild.statusLine(
        sig, (long) SignalHandlerStore.STG_SIG_DFL, true, 0);
  }

  // ---------------- native leg (owned child; QUEUED until the staged lib lands) ----------------

  /**
   * Resolves the staged library: the {@code -Dghcjvm.posi.lib} property
   * first, else the {@code GHCJVM_POSI_LIB} environment fallback. Empty
   * when neither is set (the caller refuses loudly).
   */
  static String resolveSiglo() {
    String prop = System.getProperty(PosixSignalOps.LIB_PROPERTY, "");
    if (!prop.isEmpty()) {
      return prop;
    }
    String env = System.getenv(ENV_LIB);
    return env == null ? "" : env;
  }

  private static void nativeLeg() {
    String siglo = resolveSiglo();
    if (siglo.isEmpty()) {
      check("library seam present", false,
          "REFUSED: needs -D" + PosixSignalOps.LIB_PROPERTY
              + "=<absolute libposixsignal path> or " + ENV_LIB
              + "=<absolute libposixsignal path>; the staged lib build is"
              + " integrator-owned and QUEUED (never a silent skip)");
      return;
    }
    int sig = SignalInstallNativeChild.defaultScratch();
    int bound = SignalHandlerStore.nsig();
    check("scratch in range", sig >= 1 && sig < bound, "sig=" + sig + " nsig()=" + bound);
    check("scratch settable", !SignalInstallNativeChild.isUnsettable(sig), "sig=" + sig);
    Reaped r = spawn(CHILD_MAIN, siglo, Integer.toString(sig));
    check("child completes", r.completed, "timed out after " + CHILD_TIMEOUT_SECONDS + "s");
    if (!r.completed) {
      return;
    }
    check("child exit 0", r.exit == 0, "exit " + r.exit);
    check("child zero in-child failures",
        r.out.contains("0 failed"), "stdout:\n" + r.out);
    String got = extractStatusLine(r.out);
    String want = expectedStatusLine(sig);
    check("child status byte-exact", want.equals(got),
        "want <" + want + "> got <" + got + "> stdout:\n" + r.out);
    check("child stderr empty", r.err.length == 0,
        "stderr bytes=" + r.err.length + ": "
            + new String(r.err, 0, Math.min(r.err.length, 500), StandardCharsets.UTF_8));
  }

  /** Spawn one owned child JVM with {@code -Xrs} and reap it bounded. */
  private static Reaped spawn(String mainClass, String siglo, String... childArgs) {
    String java = ProcessHandle.current().info().command().orElse("java");
    List<String> cmd = new ArrayList<>();
    cmd.add(java);
    cmd.add("-Xrs");
    cmd.add("-Xmx1g");
    cmd.add("--enable-native-access=ALL-UNNAMED");
    cmd.add("-D" + PosixSignalOps.LIB_PROPERTY + "=" + siglo);
    cmd.add("-cp");
    cmd.add(System.getProperty("java.class.path"));
    cmd.add(mainClass);
    for (String a : childArgs) {
      cmd.add(a);
    }
    ProcessBuilder pb = new ProcessBuilder(cmd);
    pb.redirectErrorStream(false);
    Process p;
    try {
      p = pb.start();
    } catch (IOException e) {
      check("spawn " + mainClass, false, String.valueOf(e));
      return new Reaped(false, -1, "", new byte[0]);
    }
    ByteArrayOutputStream errBuf = new ByteArrayOutputStream();
    Thread errDrain =
        new Thread(
            () -> {
              try (InputStream in = p.getErrorStream()) {
                in.transferTo(errBuf);
              } catch (IOException ignored) {
                // Destroyed on timeout; the timeout check below reports it.
              }
            },
            "signalinstall-stderr");
    errDrain.setDaemon(true);
    errDrain.start();
    boolean done;
    try {
      done = p.waitFor(CHILD_TIMEOUT_SECONDS, TimeUnit.SECONDS);
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      p.destroyForcibly();
      return new Reaped(false, -1, "", errBuf.toByteArray());
    }
    if (!done) {
      p.destroyForcibly();
      try {
        errDrain.join(5000);
      } catch (InterruptedException e) {
        Thread.currentThread().interrupt();
      }
      return new Reaped(false, -1, "", errBuf.toByteArray());
    }
    ByteArrayOutputStream outBuf = new ByteArrayOutputStream();
    try (InputStream in = p.getInputStream()) {
      in.transferTo(outBuf);
    } catch (IOException e) {
      check("read stdout " + mainClass, false, String.valueOf(e));
      return new Reaped(false, -1, "", errBuf.toByteArray());
    }
    try {
      errDrain.join(5000);
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
    }
    return new Reaped(
        true, p.exitValue(), outBuf.toString(StandardCharsets.UTF_8), errBuf.toByteArray());
  }
}
