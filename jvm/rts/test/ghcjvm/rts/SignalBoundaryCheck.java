// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.io.InputStream;
import java.io.PrintStream;
import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.TimeUnit;
import java.util.jar.JarEntry;
import java.util.jar.JarOutputStream;

/**
 * Signal-boundary discriminator for the Goal 0028 exit path: proves the
 * {@code Main} outer-boundary contract for SIGNAL outcomes across the three
 * legs that must never be confused.
 *
 * <ol>
 *   <li><b>EMBEDDED.</b> In-process {@code runIo} on a SIGNAL-outcome fixture
 *   (and the pure-profile {@code Main.run} drive of the same jar) never
 *   delivers: {@code runIo} returns the {@link Main#SIGNAL_TERMINAL_PENDING}
 *   sentinel with the pending request cell set, the host JVM stays alive
 *   ({@code SURVIVED-EMBEDDED}), and host signal disposition plus mask are
 *   byte-identical after the call (observed natively in an owned child;
 *   structurally proven in-parent by the still-unselected profiles).</li>
 *   <li><b>TRUE OUTER.</b> An owned child JVM running the real outer CLI
 *   boundary ({@code Main.main} on a real generated {@code PROGRAM.jar})
 *   dies BY the OS signal: waitpid-caliber {@code rc == -SIGTERM} observed
 *   through a {@code python3} reaper, never an {@code exit(255)} masquerade,
 *   never {@code SURVIVED}.</li>
 *   <li><b>255-FALLBACK.</b> Where the terminal route is genuinely
 *   unsupported (stop/continue exclusion, pure profile, bad signal number)
 *   the boundary takes the explicit marker path: the numeric outcome is
 *   asserted TOGETHER WITH the {@code cellConsumed} marker and the loud
 *   refusal diagnostic. No silent numeric exit can satisfy the byte-exact
 *   status protocol.</li>
 * </ol>
 *
 * <p>Confinement: THIS CHECK ITSELF (the parent) never selects any native
 * profile, never binds any library, and never touches a signal disposition
 * or mask. Every native terminal leg runs in an owned child JVM. The parent
 * observes death-by-signal exclusively through the reaper's waitpid status,
 * never through a synthesized {@code 128+sig} code.
 *
 * <p>BASE-GAP-001 (missing production wire, pinned by the {@code basegap.*}
 * tripwire legs): at this base nothing selects the {@code SignalTerminal}
 * getpid/kill binding on the production path ({@code Main.run --profile
 * native} selects the fd/term/iconv/math lanes plus the signal pair, but
 * never {@code SignalTerminal.selectNativeProfile}), so a bare {@code
 * Main.main} child on the SIGNAL jar exits 4 with {@code signal terminal
 * delivery refused} AFTER the reset/unblock steps. The TRUE OUTER child is
 * therefore the documented equivalent packaged entry: it performs the one
 * missing selection and then calls the REAL {@code Main.main} (argv parse,
 * profile selection, link, {@code runIo}, {@code deliverSignalTerminal} all
 * execute as production). If production ever wires the selection, the {@code
 * basegap.*} legs observe death-by-signal instead of exit 4 and fail loudly:
 * that failure is the instruction to delete the tripwire, never to weaken
 * it. Integrator fix: select the {@code SignalTerminal} profile in {@code
 * Main.run}'s native branch (or extend the signal pair).
 *
 * <p>Fixture strategy (all owned by this file; shared sources are read, never
 * edited): the in-process legs use a synthetic {@code Info.block} entry whose
 * {@code run} publishes {@code shutdownHaskellAndSignal(SIGTERM, safe)}; the
 * outer legs use a REAL jar whose generated {@code hs/main/Main} module entry
 * executes the same publish (ClassFile-API generator plus a {@code
 * ghc-jvm-link} v2 manifest, mirroring the {@code StartupCheck} shapes). The
 * jar links ({@code --link-only} exits 0) and its pure-profile end-to-end run
 * maps to the loud refused route (exit 4) BEFORE any child runs, so a broken
 * entry cannot masquerade as a boundary verdict. There is no {@code
 * tests/primops/fixtures/signalterm/} tree at this base; the SIGNAL publish
 * reuses the frozen {@link RuntimeExitOps} seam read-only.
 *
 * <p>Run (pinned JDK; the staged {@code libposixsignal} path is a required
 * seam, property wins over {@code GHCJVM_POSI_LIB}):
 *
 * <pre>
 *   JAVA_HOME=/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3 \
 *     python3 scripts/jvm_module_build_fast.py rts
 *   JAVA_HOME=/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3 \
 *     python3 scripts/jvm_module_build_fast.py rts-test
 *   "$JAVA_HOME/bin/java" --enable-native-access=ALL-UNNAMED -Xmx1g \
 *     -Dghcjvm.posi.lib=&lt;absolute libposixsignal&gt; \
 *     -cp "$BUILD_ROOT/jvm/rts:$BUILD_ROOT/jvm/rts-test" \
 *     ghcjvm.rts.SignalBoundaryCheck
 * </pre>
 *
 * <p>Exits nonzero on any failure. A missing staged library or a missing
 * {@code python3} fails its seam leg loudly; native/reaper legs do not run
 * without their seam, and the overall verdict stays red (never a silent
 * skip).
 */
public final class SignalBoundaryCheck {
  private SignalBoundaryCheck() {}

  /** Fixture signal: SIGTERM, 15 on both profiles (pinned exit-fixture value). */
  private static final int SIGTERM = 15;

  private static final boolean DARWIN =
      System.getProperty("os.name", "").startsWith("Mac");

  /** Stop/continue exclusion for the 255 leg: SIGSTOP-class per profile. */
  private static int exclusionSignal() {
    return DARWIN ? 17 : 19;
  }

  /** Environment fallback for the pre-wiring library seam (property wins). */
  private static final String ENV_LIB = "GHCJVM_POSI_LIB";

  /** Bounded wait per owned child (blocking wait, never a spin). */
  private static final long CHILD_TIMEOUT_SECONDS = 120;

  /**
   * Fixed reaper program (argv-passed, never interpolated): runs {@code
   * sys.argv[1:]} as the child and prints the true waitpid returncode
   * (negative when death is by signal). The child inherits the reaper's
   * stdout/stderr, which the parent captures on pipes.
   */
  private static final String REAPER_PROG =
      "import subprocess, sys\n"
          + "r = subprocess.run(sys.argv[1:])\n"
          + "print(\"REAPER rc=%d\" % r.returncode, flush=True)";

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

  /** Synthetic SIGNAL entry: publish safe SIGTERM, return the control. Single-shot counted. */
  static final class SignalSelf extends Code {
    int calls;

    @Override
    public int run(int label, Fiber f) {
      calls++;
      return RuntimeExitOps.shutdownAndSignal(f, (long) SIGTERM, 0L);
    }

    @Override
    public Info info(int label) {
      return Info.block(this, label, Abi.FUNCTION, "signal-self", 0, 0, 0, 0);
    }
  }

  private static Linker programLinker() {
    try {
      return new Linker(Map.of());
    } catch (Linker.Refused | Json.Refused e) {
      throw new AssertionError(e);
    }
  }

  /** Captured streams around one call (the SIGNAL-clean path must stay silent). */
  private static final class Streams {
    String out = "";
    String err = "";
  }

  private static Streams capture(Runnable r) {
    Streams s = new Streams();
    ByteArrayOutputStream outBuf = new ByteArrayOutputStream();
    ByteArrayOutputStream errBuf = new ByteArrayOutputStream();
    PrintStream prevOut = System.out;
    PrintStream prevErr = System.err;
    System.setOut(new PrintStream(outBuf, true, StandardCharsets.UTF_8));
    System.setErr(new PrintStream(errBuf, true, StandardCharsets.UTF_8));
    try {
      r.run();
    } finally {
      System.setOut(prevOut);
      System.setErr(prevErr);
    }
    s.out = outBuf.toString(StandardCharsets.UTF_8);
    s.err = errBuf.toString(StandardCharsets.UTF_8);
    return s;
  }

  public static void main(String[] args) throws Exception {
    if (args.length >= 1 && args[0].equals("--child")) {
      child(Arrays.copyOfRange(args, 1, args.length));
      return;
    }
    if (args.length != 0) {
      System.out.println("usage: SignalBoundaryCheck [--child <mode> ...]");
      System.exit(2);
      return;
    }
    parent();
  }

  // ---------------- parent orchestration (pure: selects nothing, binds nothing) ----------------

  private static void parent() throws Exception {
    System.out.println("platform=" + PosixTermOps.layoutName()
        + " sigterm=" + SIGTERM + " exclusion=" + exclusionSignal()
        + " nsig=" + SignalHandlerStore.nsig());
    selftest();
    embeddedInProcess();
    Path dir = Files.createTempDirectory("sigbound-");
    Path jar = dir.resolve("sigterm.jar");
    try {
      writeJar(jar, signalJar());
      jarLinkOnly(jar);
      jarEndToEndPure(jar);
      String siglo = resolveSiglo();
      boolean libOk = seamLib(siglo);
      boolean pyOk = seamPython();
      if (libOk) {
        embeddedObservedChild(siglo);
      } else {
        System.out.println("NOTE native legs not run: staged lib seam unresolved (see FAIL above)");
      }
      if (libOk && pyOk) {
        outerChild(siglo, jar);
        basegapChild(siglo, jar);
      } else {
        System.out.println("NOTE reaper legs not run: libOk=" + libOk + " pyOk=" + pyOk);
      }
      if (libOk) {
        fallbackExclusionChild(siglo);
      }
      fallbackRefusedChild();
    } finally {
      Files.deleteIfExists(jar);
      Files.deleteIfExists(dir);
    }
    System.out.println("SignalBoundaryCheck: " + passed + " passed, " + FAILURES.size() + " failed");
    if (!FAILURES.isEmpty()) {
      System.out.println("failures: " + FAILURES);
      System.exit(1);
    }
  }

  /** Parent must enter pure and the two fixture signi must classify exactly. */
  private static void selftest() {
    check("selftest.parent-pure-entry",
        !PosixSignalOps.isNativeProfile()
            && !PosixTermOps.isNativeProfile()
            && !SignalTerminal.isNativeProfile()
            && !NativeBootstrap.isSignalSelected()
            && Main.signalTerminalRequest == null,
        "parent entered with a selected profile or a set pending cell");
    check("selftest.term-not-excluded", !SignalTerminal.isTerminalExclusion(SIGTERM),
        "SIGTERM must take the kill path, not the 255 exclusion");
    check("selftest.exclusion-pinned", SignalTerminal.isTerminalExclusion(exclusionSignal()),
        "exclusion=" + exclusionSignal());
    check("selftest.sigterm-in-range",
        SIGTERM >= 1 && SIGTERM < SignalHandlerStore.nsig(),
        "nsig=" + SignalHandlerStore.nsig());
  }

  /**
   * EMBEDDED leg, in-parent: {@code runIo} on the SIGNAL fixture returns the
   * pending sentinel with the cell set; the JVM is alive afterwards
   * ({@code SURVIVED-EMBEDDED}); no profile selected, no stream polluted.
   * The pending cell is cleared before returning (leg-owned hygiene).
   */
  private static void embeddedInProcess() {
    CafRegistry.RUNTIME.resetForTest();
    SignalSelf code = new SignalSelf();
    Info entry = Info.block(code, 0, Abi.FUNCTION, "signal-self", 0, 0, 0, 0);
    final int[] rc = new int[1];
    Streams s = capture(() -> rc[0] = Main.runIo(
        "/tmp/sigbound-embedded.jar", entry, null, 4096, 4096, false, false, programLinker(), null));
    CafRegistry.RUNTIME.resetForTest();
    check("embedded.runio-returns-pending", rc[0] == Main.SIGNAL_TERMINAL_PENDING, "rc=" + rc[0]);
    RuntimeExitControl.Request cell = Main.signalTerminalRequest;
    check("embedded.cell-set-signal15-safe",
        cell != null
            && cell.kind() == RuntimeExitControl.Kind.SIGNAL
            && cell.value() == SIGTERM
            && !cell.fast(),
        "cell=" + cell);
    check("embedded.single-dispatch", code.calls == 1, "calls=" + code.calls);
    check("embedded.streams-silent", s.out.isEmpty() && s.err.isEmpty(),
        "out=" + trunc(s.out) + " err=" + trunc(s.err));
    check("embedded.profiles-still-unselected",
        !PosixSignalOps.isNativeProfile()
            && !PosixTermOps.isNativeProfile()
            && !SignalTerminal.isNativeProfile()
            && !NativeBootstrap.isSignalSelected(),
        "runIo must perform zero native contact in-process");
    System.out.println("SURVIVED-EMBEDDED pending=" + Main.SIGNAL_TERMINAL_PENDING + " cell=" + cell);
    Main.signalTerminalRequest = null;
    check("embedded.cell-cleared", Main.signalTerminalRequest == null, "cell still set");
  }

  private static String trunc(String s) {
    return s.length() > 300 ? s.substring(0, 300) + "..." : s.replace("\n", "\\n");
  }

  // ---------------- owned SIGNAL jar (real outer-boundary input) ----------------

  private static final MethodTypeDesc MT_INFO_BLOCK_WITH_FORMAL = MethodTypeDesc.of(
      ClassDesc.of("ghcjvm.rts.Info"), ClassDesc.of("ghcjvm.rts.Code"), ConstantDescs.CD_int,
      ConstantDescs.CD_int, ConstantDescs.CD_String, ConstantDescs.CD_int, ConstantDescs.CD_int,
      ConstantDescs.CD_int, ConstantDescs.CD_int, ConstantDescs.CD_int);

  /**
   * Generated module whose entry publishes safe SIGTERM and returns the
   * control. Loader-safe by construction: extends {@code Code}, no {@code
   * <clinit>}, references only allowlisted runtime classes ({@code
   * RuntimeExitOps} is allowlisted) plus primitives. No {@code Abi}
   * reference: the control value is the call's own return.
   */
  private static byte[] signalModule(String name) {
    ClassDesc self = ClassDesc.ofInternalName(name);
    ClassDesc code = ClassDesc.of("ghcjvm.rts.Code");
    ClassDesc info = ClassDesc.of("ghcjvm.rts.Info");
    ClassDesc fiber = ClassDesc.of("ghcjvm.rts.Fiber");
    ClassDesc exitOps = ClassDesc.of("ghcjvm.rts.RuntimeExitOps");
    MethodTypeDesc init = MethodTypeDesc.of(ConstantDescs.CD_void, info.arrayType(),
        ConstantDescs.CD_Object.arrayType(), info.arrayType());
    return ClassFile.of().build(self, clb -> {
      clb.withSuperclass(code);
      clb.withFlags(ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL | ClassFile.ACC_SUPER);
      clb.withMethodBody("<init>", init, ClassFile.ACC_PUBLIC, cb -> {
        cb.aload(0);
        cb.invokespecial(code, "<init>", MethodTypeDesc.of(ConstantDescs.CD_void));
        cb.return_();
      });
      clb.withMethodBody("run",
          MethodTypeDesc.of(ConstantDescs.CD_int, ConstantDescs.CD_int, fiber),
          ClassFile.ACC_PUBLIC, cb -> {
            cb.aload(2);
            cb.ldc((long) SIGTERM);
            cb.ldc(0L);
            cb.invokestatic(exitOps, "shutdownAndSignal",
                MethodTypeDesc.of(ConstantDescs.CD_int, fiber, ConstantDescs.CD_long,
                    ConstantDescs.CD_long));
            cb.ireturn();
          });
      clb.withMethodBody("info", MethodTypeDesc.of(info, ConstantDescs.CD_int),
          ClassFile.ACC_PUBLIC, cb -> {
            cb.aload(0);
            cb.iload(1);
            cb.ldc(Abi.FUNCTION);
            cb.ldc(name);
            cb.iconst_0();
            cb.iconst_0();
            cb.iconst_1();
            cb.iconst_0();
            cb.iconst_0();
            cb.invokestatic(
                ClassDesc.of("ghcjvm.rts.Info"), "blockWithFormal", MT_INFO_BLOCK_WITH_FORMAL);
            cb.areturn();
          });
    });
  }

  /** The {@code --io} manifest shape: arity 1, no int args, one lifted result. */
  private static byte[] signalManifest(String module, String klass) {
    Map<String, Object> id = Map.of(
        "entity", "binding", "module", module, "name", "main", "ns", "v", "unit", "main");
    Map<String, Object> fn = Map.of("id", id, "refs", List.of(), "kind", "function", "label", 0,
        "arity", 1, "arg_reps", List.of(), "result_reps", List.of("lifted"));
    return Json.render(Map.ofEntries(Map.entry("format", "ghc-jvm-link"), Map.entry("version", 2),
            Map.entry("rts_abi", Abi.RTS_ABI), Map.entry("unit", "main"), Map.entry("module", module),
            Map.entry("class", klass), Map.entry("bindings", List.of(fn)),
            Map.entry("imports", List.of()), Map.entry("statics", List.of()),
            Map.entry("constructors", List.of()), Map.entry("static_defs", List.of())))
        .getBytes(StandardCharsets.UTF_8);
  }

  private static Map<String, byte[]> signalJar() {
    Map<String, byte[]> files = new HashMap<>();
    files.put("hs/main/Main.class", signalModule("hs/main/Main"));
    files.put("hs/main/Main.link.json", signalManifest("Main", "hs/main/Main"));
    return files;
  }

  private static void writeJar(Path jar, Map<String, byte[]> files) throws Exception {
    try (JarOutputStream o = new JarOutputStream(Files.newOutputStream(jar))) {
      for (Map.Entry<String, byte[]> e : files.entrySet()) {
        o.putNextEntry(new JarEntry(e.getKey()));
        o.write(e.getValue());
        o.closeEntry();
      }
    }
  }

  /** Captured outcome of one in-parent {@code Main.run} drive. */
  private static final class Drove {
    int exit;
    String out = "";
    String err = "";
  }

  private static Drove drive(String[] argv) {
    Drove r = new Drove();
    CafRegistry.RUNTIME.resetForTest();
    final int[] rc = new int[1];
    Streams s = capture(() -> rc[0] = Main.run(argv));
    CafRegistry.RUNTIME.resetForTest();
    r.exit = rc[0];
    r.out = s.out;
    r.err = s.err;
    return r;
  }

  /** The owned jar must link before any child runs it. */
  private static void jarLinkOnly(Path jar) {
    Drove r = drive(new String[] {"--link-only", "--io", jar.toString(), "Main.main"});
    check("jar.link-only-exits-0", r.exit == Abi.EXIT_OK, "exit=" + r.exit + " " + trunc(r.err));
    check("jar.link-only-silent", r.out.isEmpty() && r.err.isEmpty(),
        "out=" + trunc(r.out) + " err=" + trunc(r.err));
  }

  /**
   * Positive control: the real in-process {@code Main.run --io} on the SIGNAL
   * jar must reach the boundary and return PENDING with the cell SET (the
   * adopted embedded contract: run/runIo never deliver a host signal
   * themselves; the true outer boundary claims the pending request).
   * A subsequent fresh run clears the cell (the discard path). Safe
   * in-parent: the host survives (this check keeps running) and no
   * delivery diagnostic appears in-process.
   */
  private static void jarEndToEndPure(Path jar) {
    Drove r = drive(new String[] {"--io", jar.toString(), "Main.main"});
    check("jar.endtoend-pure-run-pending", r.exit == Main.SIGNAL_TERMINAL_PENDING,
        "exit=" + r.exit);
    check("jar.endtoend-no-inprocess-delivery",
        !r.err.contains("signal terminal") && !r.out.contains("signal terminal"),
        trunc(r.err) + trunc(r.out));
    RuntimeExitControl.Request cell = Main.signalTerminalRequest;
    check("jar.endtoend-cell-pending",
        cell != null
            && cell.kind() == RuntimeExitControl.Kind.SIGNAL
            && cell.value() == SIGTERM
            && !cell.fast(),
        "cell=" + cell);
    Drove r2 = drive(new String[] {"--link-only", "--io", jar.toString(), "Main.main"});
    check("jar.endtoend-fresh-clears", Main.signalTerminalRequest == null && r2.exit == 0,
        "cell still set or fresh run failed");
    Main.signalTerminalRequest = null;
  }

  // ---------------- seams (loud refusal, never silent skip) ----------------

  /**
   * Resolves the staged library: the {@code -Dghcjvm.posi.lib} property
   * first, else the {@code GHCJVM_POSI_LIB} environment fallback. Empty when
   * neither is set (the caller fails loudly).
   */
  static String resolveSiglo() {
    String prop = System.getProperty(PosixSignalOps.LIB_PROPERTY, "");
    if (!prop.isEmpty()) {
      return prop;
    }
    String env = System.getenv(ENV_LIB);
    return env == null ? "" : env;
  }

  private static boolean seamLib(String siglo) {
    check("seam.posi-lib-present", !siglo.isEmpty(),
        "REFUSED: needs -D" + PosixSignalOps.LIB_PROPERTY
            + "=<absolute libposixsignal path> or " + ENV_LIB + "=<absolute libposixsignal path>");
    if (siglo.isEmpty()) {
      return false;
    }
    boolean readable = Files.isReadable(Path.of(siglo));
    check("seam.posi-lib-readable", readable, siglo);
    if (readable) {
      System.out.println("staged-lib=" + siglo);
    }
    return readable;
  }

  /** The reaper needs a working {@code python3} on PATH. */
  private static boolean seamPython() {
    ChildResult r;
    try {
      r = runChild(List.of("python3", "--version"), 30);
    } catch (Exception e) {
      check("seam.python3-present", false, String.valueOf(e));
      return false;
    }
    boolean ok = r.done && r.exit == 0;
    check("seam.python3-present", ok,
        "done=" + r.done + " exit=" + r.exit + " out=" + trunc(r.out) + " err=" + trunc(r.err));
    if (ok) {
      System.out.println("reaper-python=" + trunc((r.out + r.err).trim()));
    }
    return ok;
  }

  // ---------------- owned-child spawn and waitpid-caliber reaping ----------------

  private record ChildResult(boolean done, int exit, String out, String err) {}

  /** A reaped reaper run: the TRUE waitpid returncode plus the child bytes. */
  private record Reaped(boolean done, int rc, boolean single, String out, String err) {}

  private static Thread drainer(InputStream in, ByteArrayOutputStream buf, String name) {
    Thread t = new Thread(() -> {
      try (InputStream s = in) {
        s.transferTo(buf);
      } catch (IOException ignored) {
        // Child destroyed or pipe closed; the buffer keeps what arrived.
      }
    }, name);
    t.setDaemon(true);
    return t;
  }

  /**
   * Run an owned child with both pipes drained concurrently under a
   * parent-owned deadline. Drains start before the wait; a missed deadline
   * kills; only ending within the deadline reports done.
   */
  private static ChildResult runChild(List<String> cmd, long timeoutSeconds) throws Exception {
    Process p = new ProcessBuilder(cmd).redirectErrorStream(false).start();
    ByteArrayOutputStream outBuf = new ByteArrayOutputStream();
    ByteArrayOutputStream errBuf = new ByteArrayOutputStream();
    Thread outDrain = drainer(p.getInputStream(), outBuf, "sigbound-stdout");
    Thread errDrain = drainer(p.getErrorStream(), errBuf, "sigbound-stderr");
    outDrain.start();
    errDrain.start();
    boolean metDeadline = p.waitFor(timeoutSeconds, TimeUnit.SECONDS);
    if (!metDeadline) {
      p.destroyForcibly();
      p.waitFor(30, TimeUnit.SECONDS);
    }
    outDrain.join(10_000);
    errDrain.join(10_000);
    boolean reaped = !p.isAlive();
    return new ChildResult(metDeadline && reaped, reaped ? p.exitValue() : -1,
        outBuf.toString(StandardCharsets.UTF_8), errBuf.toString(StandardCharsets.UTF_8));
  }

  /** Owned-child JVM argv: {@code -Xrs}, pinned heap, native access, forwarded seam. */
  private static List<String> javaArgv(String siglo, String mainClass, String... args) {
    List<String> cmd = new ArrayList<>();
    cmd.add(System.getProperty("java.home") + "/bin/java");
    cmd.add("-Xrs");
    cmd.add("-Xmx1g");
    cmd.add("--enable-native-access=ALL-UNNAMED");
    if (siglo != null) {
      cmd.add("-D" + PosixSignalOps.LIB_PROPERTY + "=" + siglo);
    }
    cmd.add("-cp");
    cmd.add(System.getProperty("java.class.path"));
    cmd.add(mainClass);
    cmd.addAll(Arrays.asList(args));
    return cmd;
  }

  /**
   * Run an owned JVM child UNDER the python reaper so the observed returncode
   * is waitpid-caliber (negative on death-by-signal). Returns the parsed
   * returncode ({@code Integer.MIN_VALUE} when the marker is missing or
   * ambiguous — never a guess) plus the child bytes.
   */
  private static Reaped runReaped(List<String> javaCmd) throws Exception {
    List<String> cmd = new ArrayList<>(List.of("python3", "-c", REAPER_PROG));
    cmd.addAll(javaCmd);
    ChildResult r = runChild(cmd, CHILD_TIMEOUT_SECONDS);
    if (!r.done) {
      return new Reaped(false, Integer.MIN_VALUE, false, r.out, r.err);
    }
    String found = null;
    boolean ambiguous = false;
    for (String line : r.out.split("\n", -1)) {
      if (line.startsWith("REAPER rc=")) {
        if (found != null) {
          ambiguous = true;
        }
        found = line;
      }
    }
    if (found == null || ambiguous) {
      return new Reaped(true, Integer.MIN_VALUE, false, r.out, r.err);
    }
    int rc;
    try {
      rc = Integer.parseInt(found.substring("REAPER rc=".length()).trim());
    } catch (NumberFormatException e) {
      return new Reaped(true, Integer.MIN_VALUE, false, r.out, r.err);
    }
    return new Reaped(true, rc, true, r.out, r.err);
  }

  /** Child bytes minus the single REAPER line (the TRUE OUTER child must print nothing). */
  private static String childBytesMinusReaper(String out) {
    StringBuilder b = new StringBuilder();
    for (String line : out.split("\n", -1)) {
      if (line.startsWith("REAPER rc=")) {
        continue;
      }
      if (!line.isEmpty()) {
        b.append(line).append('\n');
      }
    }
    return b.toString();
  }

  // ---------------- child status protocol (single builders, no drift) ----------------

  static final String TAG_EMBEDDED_OBSERVED = "SIGBOUND-EMBEDDED-OBSERVED";
  static final String TAG_FALLBACK_255 = "SIGBOUND-FALLBACK-255";
  static final String TAG_FALLBACK_REFUSED = "SIGBOUND-FALLBACK-REFUSED";

  static String embeddedObservedStatus(
      boolean dispUnchanged, boolean maskUnchanged, boolean pending, int failures) {
    return TAG_EMBEDDED_OBSERVED
        + " dispUnchanged=" + (dispUnchanged ? 1 : 0)
        + " maskUnchanged=" + (maskUnchanged ? 1 : 0)
        + " pending=" + (pending ? 1 : 0)
        + " failures=" + failures;
  }

  static String fallback255Status(int rc, boolean cellConsumed, int failures) {
    return TAG_FALLBACK_255
        + " rc=" + rc
        + " cellConsumed=" + (cellConsumed ? 1 : 0)
        + " failures=" + failures;
  }

  static String fallbackRefusedStatus(int rc15, int rc0, boolean cellConsumed, int failures) {
    return TAG_FALLBACK_REFUSED
        + " rc15=" + rc15
        + " rc0=" + rc0
        + " cellConsumed=" + (cellConsumed ? 1 : 0)
        + " failures=" + failures;
  }

  /** The single status line for {@code tag}, or null when missing/ambiguous (never a guess). */
  static String extractStatusLine(String stdout, String tag) {
    String found = null;
    for (String line : stdout.split("\n", -1)) {
      if (line.startsWith(tag + " ")) {
        if (found != null) {
          return null;
        }
        found = line;
      }
    }
    return found;
  }

  // ---------------- parent legs over owned children ----------------

  /**
   * EMBEDDED leg, natively observed: the owned child selects ONLY the
   * disposition lane, snapshots SIGTERM disposition plus the thread mask,
   * runs the same in-process {@code runIo} SIGNAL path, and must observe the
   * pending sentinel with byte-identical disposition and mask.
   */
  private static void embeddedObservedChild(String siglo) throws Exception {
    ChildResult r = runChild(
        javaArgv(siglo, "ghcjvm.rts.SignalBoundaryCheck", "--child", "embedded-observed"),
        CHILD_TIMEOUT_SECONDS);
    check("embedded-observed.child-completes", r.done, "hang");
    if (!r.done) {
      return;
    }
    check("embedded-observed.child-exit-0", r.exit == 0, "exit=" + r.exit + " " + trunc(r.out));
    String want = embeddedObservedStatus(true, true, true, 0);
    String got = extractStatusLine(r.out, TAG_EMBEDDED_OBSERVED);
    check("embedded-observed.status-byte-exact", want.equals(got),
        "want <" + want + "> got <" + got + "> stdout:\n" + r.out);
    check("embedded-observed.stderr-empty", r.err.isEmpty(), trunc(r.err));
  }

  /**
   * TRUE OUTER leg: the owned child runs the real {@code Main.main} on the
   * real SIGNAL jar (plus the one documented missing selection wire) and
   * must DIE BY SIGTERM: reaper {@code rc == -15}, never 255, never
   * SURVIVED, no streams.
   */
  private static void outerChild(String siglo, Path jar) throws Exception {
    Reaped r = runReaped(javaArgv(
        siglo, "ghcjvm.rts.SignalBoundaryCheck", "--child", "outer", jar.toString()));
    check("outer.child-completes", r.done, "hang");
    if (!r.done) {
      return;
    }
    check("outer.reaper-single", r.single && r.rc != Integer.MIN_VALUE,
        "missing/ambiguous REAPER line. out=" + trunc(r.out) + " err=" + trunc(r.err));
    check("outer.died-by-sigterm", r.rc == -SIGTERM,
        "waitpid rc=" + r.rc + " want " + (-SIGTERM)
            + " out=" + trunc(r.out) + " err=" + trunc(r.err));
    check("outer.no-255-masquerade", r.rc != 255,
        "child exited 255: survived the terminal action. out=" + trunc(r.out));
    check("outer.no-survived",
        !r.out.contains("SURVIVED") && !r.err.contains("SURVIVED"),
        "out=" + trunc(r.out) + " err=" + trunc(r.err));
    check("outer.streams-empty",
        childBytesMinusReaper(r.out).isEmpty() && r.err.isEmpty(),
        "out=" + trunc(r.out) + " err=" + trunc(r.err));
  }

  /**
   * BASE-GAP-001 tripwire: the BARE production boundary ({@code
   * ghcjvm.rts.Main} as the child main class, no pre-selection) currently
   * exits 4 with the loud refused-delivery diagnostic because nothing
   * selects the {@code SignalTerminal} binding. If production ever wires
   * the selection this leg observes death-by-signal and fails LOUDLY: that
   * failure is the instruction to DELETE this leg, never to weaken it.
   */
  private static void basegapChild(String siglo, Path jar) throws Exception {
    Reaped r = runReaped(javaArgv(siglo, "ghcjvm.rts.Main",
        "--io", "--profile", "native", jar.toString(), "Main.main"));
    check("basegap.child-completes", r.done, "hang");
    if (!r.done) {
      return;
    }
    check("basegap.bare-main-exits-4-TRIPWIRE", r.rc == Abi.EXIT_FAULT,
        "waitpid rc=" + r.rc + " want 4 (BASE-GAP-001: if this is -15 the production wire"
            + " landed — DELETE this leg, do not weaken it). out=" + trunc(r.out)
            + " err=" + trunc(r.err));
    check("basegap.refusal-diagnostic",
        r.err.contains("signal terminal delivery refused"), trunc(r.err));
    check("basegap.streams-clean",
        childBytesMinusReaper(r.out).isEmpty(), "out=" + trunc(r.out));
    check("basegap.no-death-by-signal", r.rc != -SIGTERM,
        "bare Main.main died by the signal: BASE-GAP-001 closed — DELETE this leg");
  }

  /**
   * 255-FALLBACK leg, exclusion route: the owned child delivers an
   * exclusion-signal request through the real boundary helper and must
   * observe {@code rc == 255} TOGETHER WITH the consumed-cell marker and
   * survival — the explicit marker path, never a silent numeric exit.
   */
  private static void fallbackExclusionChild(String siglo) throws Exception {
    ChildResult r = runChild(
        javaArgv(siglo, "ghcjvm.rts.SignalBoundaryCheck", "--child", "fallback-exclusion"),
        CHILD_TIMEOUT_SECONDS);
    check("fallback255.child-completes", r.done, "hang");
    if (!r.done) {
      return;
    }
    check("fallback255.child-exit-0", r.exit == 0, "exit=" + r.exit + " " + trunc(r.out));
    String want = fallback255Status(255, true, 0);
    String got = extractStatusLine(r.out, TAG_FALLBACK_255);
    check("fallback255.status-byte-exact", want.equals(got),
        "want <" + want + "> got <" + got + "> stdout:\n" + r.out);
    check("fallback255.stderr-empty", r.err.isEmpty(), trunc(r.err));
  }

  /**
   * 255-FALLBACK leg, refused routes: the owned PURE child (no seam, no
   * selection) delivers a valid-signal request with no terminal route and a
   * bad-signal request, and must observe exit 4 TOGETHER WITH the
   * consumed-cell marker and the loud refusal diagnostic on each.
   */
  private static void fallbackRefusedChild() throws Exception {
    ChildResult r = runChild(
        javaArgv(null, "ghcjvm.rts.SignalBoundaryCheck", "--child", "fallback-refused"),
        CHILD_TIMEOUT_SECONDS);
    check("fallback-refused.child-completes", r.done, "hang");
    if (!r.done) {
      return;
    }
    check("fallback-refused.child-exit-0", r.exit == 0, "exit=" + r.exit + " " + trunc(r.out));
    String want = fallbackRefusedStatus(Abi.EXIT_FAULT, Abi.EXIT_FAULT, true, 0);
    String got = extractStatusLine(r.out, TAG_FALLBACK_REFUSED);
    check("fallback-refused.status-byte-exact", want.equals(got),
        "want <" + want + "> got <" + got + "> stdout:\n" + r.out);
    check("fallback-refused.stderr-empty", r.err.isEmpty(), trunc(r.err));
  }

  // ---------------- owned children (argv-selected modes of this same class) ----------------

  private static void child(String[] args) {
    if (args.length == 1 && args[0].equals("embedded-observed")) {
      childEmbeddedObserved();
      return;
    }
    if (args.length == 2 && args[0].equals("outer")) {
      childOuter(args[1]);
      return;
    }
    if (args.length == 1 && args[0].equals("fallback-exclusion")) {
      childFallbackExclusion();
      return;
    }
    if (args.length == 1 && args[0].equals("fallback-refused")) {
      childFallbackRefused();
      return;
    }
    System.out.println("REFUSED: SignalBoundaryCheck --child takes embedded-observed"
        + " | outer <jar> | fallback-exclusion | fallback-refused; got "
        + Arrays.toString(args));
    System.exit(2);
  }

  /** In-child check printer (failures accumulate; the status line carries the count). */
  private static final class ChildChecks {
    final List<String> failures = new ArrayList<>();
    int passed;

    void check(String name, boolean ok, String detail) {
      System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
      if (ok) {
        passed++;
      } else {
        failures.add(name);
      }
    }
  }

  private static String dispText(int[] d) {
    return "kind=" + d[0] + " flags=" + d[1] + " maskEmpty=" + d[2];
  }

  /**
   * EMBEDDED-OBSERVED child: minimal lane selection (disposition lane only),
   * snapshot, in-process {@code runIo} SIGNAL path, resnapshot, compare.
   * Prints {@code SURVIVED-EMBEDDED-OBSERVED} by staying alive to print it.
   */
  private static void childEmbeddedObserved() {
    ChildChecks c = new ChildChecks();
    boolean dispUnchanged = false;
    boolean maskUnchanged = false;
    boolean pending = false;
    try {
      PosixSignalOps.selectNativeProfile();
      c.check("lane.selected", PosixSignalOps.isNativeProfile(), "disposition lane unselected?!");
      c.check("lane.minimal",
          !PosixTermOps.isNativeProfile() && !SignalTerminal.isNativeProfile(),
          "over-selected: only the disposition lane is needed here");
      System.out.println("bound libraries: " + PosixSignalOps.boundLibrary());
      int[] d0 = PosixSignalOps.describe(SIGTERM);
      byte[] m0 = PosixSignalOps.maskSnapshot();
      CafRegistry.RUNTIME.resetForTest();
      SignalSelf code = new SignalSelf();
      Info entry = Info.block(code, 0, Abi.FUNCTION, "signal-self", 0, 0, 0, 0);
      final int[] rc = new int[1];
      Streams s = capture(() -> rc[0] = Main.runIo("/tmp/sigbound-embedded-observed.jar", entry,
          null, 4096, 4096, false, false, programLinker(), null));
      CafRegistry.RUNTIME.resetForTest();
      int[] d1 = PosixSignalOps.describe(SIGTERM);
      byte[] m1 = PosixSignalOps.maskSnapshot();
      RuntimeExitControl.Request cell = Main.signalTerminalRequest;
      pending = rc[0] == Main.SIGNAL_TERMINAL_PENDING
          && cell != null
          && cell.kind() == RuntimeExitControl.Kind.SIGNAL
          && cell.value() == SIGTERM
          && !cell.fast();
      c.check("runio.pending-with-cell", pending, "rc=" + rc[0] + " cell=" + cell);
      c.check("runio.single-dispatch", code.calls == 1, "calls=" + code.calls);
      c.check("runio.streams-silent", s.out.isEmpty() && s.err.isEmpty(),
          "out=" + trunc(s.out) + " err=" + trunc(s.err));
      dispUnchanged = Arrays.equals(d0, d1);
      c.check("host.sigterm-disposition-unchanged", dispUnchanged,
          "before={" + dispText(d0) + "} after={" + dispText(d1) + "}");
      maskUnchanged = Arrays.equals(m0, m1);
      c.check("host.mask-unchanged", maskUnchanged,
          "mask bytes differ: len " + m0.length + "->" + m1.length);
      Main.signalTerminalRequest = null;
      c.check("hygiene.cell-cleared", Main.signalTerminalRequest == null, "cell still set");
      System.out.println("SURVIVED-EMBEDDED-OBSERVED disp=" + dispText(d1)
          + " maskLen=" + m1.length);
    } catch (Throwable t) {
      c.check("no-unexpected-throwable", false, String.valueOf(t));
    }
    System.out.println("SignalBoundaryCheck-child[embedded-observed]: " + c.passed + " passed, "
        + c.failures.size() + " failed");
    System.out.println(
        embeddedObservedStatus(dispUnchanged, maskUnchanged, pending, c.failures.size()));
    if (!c.failures.isEmpty()) {
      System.exit(1);
    }
  }

  /**
   * TRUE OUTER child: the equivalent packaged entry. Performs the one
   * production-missing selection (BASE-GAP-001) and then calls the REAL
   * {@code Main.main} on the real SIGNAL jar. Must die by SIGTERM; the
   * trailing exit is an impossibility guard, never a masquerade.
   */
  private static void childOuter(String jar) {
    NativeBootstrap.selectNative();
    NativeBootstrap.selectSignalNative();
    SignalTerminal.selectNativeProfile();
    Main.main(new String[] {"--io", "--profile", "native", jar, "Main.main"});
    System.exit(99);
  }

  /**
   * FALLBACK-255 child: full terminal selection, then the real boundary
   * helper delivers an exclusion-signal request. Must return 255 WITH the
   * cell consumed and the process alive to print the marker.
   */
  private static void childFallbackExclusion() {
    ChildChecks c = new ChildChecks();
    int rc = -1;
    boolean consumed = false;
    try {
      NativeBootstrap.selectNative();
      NativeBootstrap.selectSignalNative();
      SignalTerminal.selectNativeProfile();
      int excl = exclusionSignal();
      c.check("route.exclusion-classified", SignalTerminal.isTerminalExclusion(excl),
          "excl=" + excl);
      Main.signalTerminalRequest =
          new RuntimeExitControl.Request(excl, false, RuntimeExitControl.Kind.SIGNAL);
      final int[] out = new int[1];
      Streams s = capture(() -> out[0] = Main.deliverSignalTerminal());
      rc = out[0];
      consumed = Main.signalTerminalRequest == null;
      c.check("deliver.returns-255", rc == 255, "rc=" + rc);
      c.check("deliver.cell-consumed", consumed, "cell still set");
      c.check("deliver.streams-silent", s.out.isEmpty() && s.err.isEmpty(),
          "out=" + trunc(s.out) + " err=" + trunc(s.err));
      System.out.println("SURVIVED-FALLBACK-255 rc=" + rc + " cellConsumed=" + consumed);
    } catch (Throwable t) {
      c.check("no-unexpected-throwable", false, String.valueOf(t));
    }
    System.out.println("SignalBoundaryCheck-child[fallback-exclusion]: " + c.passed + " passed, "
        + c.failures.size() + " failed");
    System.out.println(fallback255Status(rc, consumed, c.failures.size()));
    if (!c.failures.isEmpty()) {
      System.exit(1);
    }
  }

  /**
   * FALLBACK-REFUSED child: pure profile (no seam forwarded, none selected).
   * A valid-signal request with no terminal route and a bad-signal request
   * must each map to exit 4 WITH the cell consumed and the loud refusal
   * diagnostic — the explicit marker path. (In-process twins of these rows
   * live in {@code W1SchedAcceptBridge.exitSignalTerminalRouting}; this leg
   * pins them through the owned-child marker protocol.)
   */
  private static void childFallbackRefused() {
    ChildChecks c = new ChildChecks();
    int rc15 = -1;
    int rc0 = -1;
    boolean consumed = false;
    try {
      c.check("purity.no-seam",
          System.getProperty(PosixSignalOps.LIB_PROPERTY, "").isEmpty(),
          "seam leaked into the pure child");
      c.check("purity.nothing-selected",
          !PosixSignalOps.isNativeProfile()
              && !PosixTermOps.isNativeProfile()
              && !SignalTerminal.isNativeProfile(),
          "pure child must select nothing");
      Main.signalTerminalRequest =
          new RuntimeExitControl.Request(SIGTERM, false, RuntimeExitControl.Kind.SIGNAL);
      final int[] o15 = new int[1];
      Streams s15 = capture(() -> o15[0] = Main.deliverSignalTerminal());
      rc15 = o15[0];
      boolean c15 = Main.signalTerminalRequest == null;
      c.check("refused.valid-signal-maps-4", rc15 == Abi.EXIT_FAULT, "rc=" + rc15);
      c.check("refused.valid-signal-consumes", c15, "cell still set");
      c.check("refused.valid-signal-loud",
          s15.err.contains("signal terminal delivery refused"), trunc(s15.err));
      Main.signalTerminalRequest =
          new RuntimeExitControl.Request(0, false, RuntimeExitControl.Kind.SIGNAL);
      final int[] o0 = new int[1];
      Streams s0 = capture(() -> o0[0] = Main.deliverSignalTerminal());
      rc0 = o0[0];
      boolean c0 = Main.signalTerminalRequest == null;
      c.check("refused.bad-signal-maps-4", rc0 == Abi.EXIT_FAULT, "rc=" + rc0);
      c.check("refused.bad-signal-consumes", c0, "cell still set");
      c.check("refused.bad-signal-loud",
          s0.err.contains("signal terminal delivery refused"), trunc(s0.err));
      consumed = c15 && c0;
      System.out.println(
          "SURVIVED-FALLBACK-REFUSED rc15=" + rc15 + " rc0=" + rc0 + " cellConsumed=" + consumed);
    } catch (Throwable t) {
      c.check("no-unexpected-throwable", false, String.valueOf(t));
    }
    System.out.println("SignalBoundaryCheck-child[fallback-refused]: " + c.passed + " passed, "
        + c.failures.size() + " failed");
    System.out.println(fallbackRefusedStatus(rc15, rc0, consumed, c.failures.size()));
    if (!c.failures.isEmpty()) {
      System.exit(1);
    }
  }
}
