// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.ByteArrayOutputStream;
import java.io.InputStream;
import java.io.OutputStream;
import java.lang.reflect.Constructor;
import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.lang.reflect.Modifier;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Comparator;
import java.util.HashSet;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.TreeMap;
import java.util.concurrent.TimeUnit;
import java.util.jar.Attributes;
import java.util.jar.JarEntry;
import java.util.jar.JarFile;
import java.util.jar.JarOutputStream;
import java.util.jar.Manifest;

/**
 * Checks for {@link Reexec} (Goal 0028 packaging, queue 2): genuine-exec
 * {@code -Xrs} re-grant, option (a) of the launcher-design decision.
 *
 * <p>Legs. (1) Frozen surface pin + {@link Loader} non-listing. (2) Exact
 * exec-argv pin ({@code [javaBin, -Xrs, -Dghcjvm.reexec.xrs=true, -jar,
 * selfJar, ...args]}, no {@code --enable-native-access} anywhere — the jar
 * manifest provides the grant). (3) In-process validation negatives (null /
 * missing jar, null args, null element; all refuse BEFORE any exec, so the
 * parent image is never replaced). (4) Marker-plus-{@code -Xrs} CONTINUE in
 * an owned child (marker ALONE never continues: a forged marker without a
 * real {@code -Xrs} in the VM input args re-execs; the forged-marker child
 * observes {@code -Xrs} post-exec, proving termination). (5)
 * Marker-plus-{@code -Xrs}-without-grant refusal in an owned ungranted
 * child. (6) Genuine-exec legs through owned fixture JVMs: an intermediate
 * launcher-fixture jar ({@code Main-Class: ghcjvm.rts.ReexecCheck}, manifest
 * native-access grant, zero flags) runs {@code execProbe}, which records
 * its PID and calls the real {@link Reexec#ensureGrants}; the exec'd
 * probe-fixture jar records PID, grant, marker, JVM input args, its own
 * {@code ensureGrants} outcome, and every forwarded arg byte-exact. The
 * parent asserts the PID CHAIN (pre-exec pid == post-exec record pid ==
 * observed child PID: the exec proof — a spawn would change the PID),
 * {@code -Xrs} present in the new image's input args, native access granted
 * with NO flags (the manifest route), {@code reexec=CONTINUE} (the
 * loop-prevention proof: had the marked image exec'd again it would never
 * reach the record write), byte-exact argv (spaces, quotes, backslash,
 * empty, unicode), and exit propagation (0, 7, and 143 for self-TERM — the
 * OS-visible outcome of the exec'd image itself). (7) Forged-marker re-exec:
 * the launcher runs WITH the marker but WITHOUT {@code -Xrs}; the parent
 * asserts it still execs (PID chain, {@code -Xrs} once post-exec, {@code
 * reexec=CONTINUE}, argv exact). (8) In-process default-caps pin: an
 * empty selection gains {@code -Xmx1g} + {@code
 * -XX:ActiveProcessorCount=4}; each user-capped dimension suppresses
 * only its own default. (9) In-process tmpdir-fallback pin: explicit
 * -D wins, else the owned standard TMPDIR ships, else null.
 *
 * <p>There is deliberately NO timeout/kill leg for {@code ensureGrants}
 * itself: genuine exec is one atomic syscall — no child, no wait, nothing
 * to reap or time out. Owned fixture children of THIS check are bounded
 * (60 s waits, forcible destroy on stall), argv-safe ({@link ProcessBuilder}
 * lists, never a shell), sanitized-env (credential-bearing variables
 * stripped, best effort), and reaped in all paths (every leg asserts {@code
 * !isAlive} plus an exit value).
 *
 * <p>Run: {@code java --enable-native-access=ALL-UNNAMED -cp
 * <rts>:<rts-test> ghcjvm.rts.ReexecCheck}. The flag grants THIS check JVM
 * (which runs via {@code -cp}, not {@code -jar}) the access the marker leg
 * verifies; every fixture child runs with ZERO flags to prove the manifest
 * route. Exits nonzero on any failure.
 *
 * <p>QUALIFIED TRIPLE: Temurin JDK 25 on darwin64/aarch64 only (the platform
 * gate fails loudly elsewhere). Fixture exit codes: 41 probe internal error,
 * 42 execProbe/reexec refusal, 43 refusedProbe/continueProbe mismatch, 99
 * TERM fallback (probe survived SIGTERM) — all distinct from forwarded 0/7
 * and from 143.
 *
 * <p>CONSTRAINT: the {@code execProbe}/{@code refusedProbe}/{@code
 * continueProbe} code paths reference ONLY {@link Reexec} plus the JDK — the
 * fixture jars carry just {@code ReexecCheck} + {@code Reexec} classes, so
 * any other RTS reference on those paths would fail loudly in the fixture
 * child, not here.
 */
public final class ReexecCheck {
  private ReexecCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static final long CHILD_TIMEOUT_SECONDS = 60;

  private static final int CONTINUE_EXPECTED = Integer.MIN_VALUE + 1;

  private static final String MARKER = "ghcjvm.reexec.xrs";

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  public static void main(String[] args) throws Exception {
    if (args.length >= 1 && args[0].equals("execProbe")) {
      execProbe(Arrays.copyOfRange(args, 1, args.length));
      return;
    }
    if (args.length == 1 && args[0].equals("refusedProbe")) {
      refusedProbe();
      return;
    }
    if (args.length == 1 && args[0].equals("continueProbe")) {
      continueProbe();
      return;
    }
    runAll();
  }

  // ---- fixture-child entry points (Reexec + JDK only) ----

  private static void execProbe(String[] args) {
    String probejar = null;
    String pidfile = null;
    List<String> forwarded = new ArrayList<>();
    boolean dashdash = false;
    for (String a : args) {
      if (!dashdash && a.equals("--")) {
        dashdash = true;
        continue;
      }
      if (!dashdash && a.startsWith("--probejar=")) {
        probejar = a.substring("--probejar=".length());
        continue;
      }
      if (!dashdash && a.startsWith("--pidfile=")) {
        pidfile = a.substring("--pidfile=".length());
        continue;
      }
      if (!dashdash) {
        System.err.println("execProbe: bad arg before --: " + a);
        Runtime.getRuntime().halt(42);
      }
      forwarded.add(a);
    }
    if (probejar == null || pidfile == null) {
      System.err.println("execProbe: missing --probejar/--pidfile");
      Runtime.getRuntime().halt(42);
    }
    try {
      Files.writeString(
          Path.of(pidfile),
          Long.toString(ProcessHandle.current().pid()),
          StandardCharsets.UTF_8);
    } catch (Exception e) {
      System.err.println("execProbe: cannot write pidfile: " + e);
      Runtime.getRuntime().halt(42);
    }
    try {
      Reexec.ensureGrants(Path.of(probejar), forwarded);
      System.err.println("execProbe: ensureGrants returned in an unmarked image (must exec)");
      Runtime.getRuntime().halt(42);
    } catch (IllegalStateException e) {
      System.err.println("REFUSED: " + e.getMessage());
      Runtime.getRuntime().halt(42);
    }
  }

  private static void refusedProbe() {
    try {
      Reexec.ensureGrants(Path.of("nonexistent-self.jar"), List.of());
      System.err.println("refusedProbe: expected REFUSED, continued in process");
      Runtime.getRuntime().halt(43);
    } catch (IllegalStateException e) {
      String m = e.getMessage();
      if (m != null && m.contains("native access")) {
        return;
      }
      System.err.println("refusedProbe: wrong refusal: " + m);
      Runtime.getRuntime().halt(43);
    }
  }

  /**
   * Expects marker-plus-{@code -Xrs} CONTINUE (the jar/args are dummies,
   * ignored on the CONTINUE path). A forged marker WITHOUT {@code -Xrs}
   * validates instead and refuses on the missing jar — also proving marker
   * != proof. Exit 0 on CONTINUE, halt 43 otherwise.
   */
  private static void continueProbe() {
    try {
      int rc = Reexec.ensureGrants(Path.of("nonexistent-self.jar"), List.of());
      if (rc == CONTINUE_EXPECTED) {
        return;
      }
      System.err.println("continueProbe: wrong rc " + rc + " (want CONTINUE)");
      Runtime.getRuntime().halt(43);
    } catch (IllegalStateException e) {
      System.err.println("continueProbe: refused (want CONTINUE): " + e.getMessage());
      Runtime.getRuntime().halt(43);
    }
  }

  // ---- parent legs ----

  private static void runAll() throws Exception {
    String layout = PosixTermOps.layoutName();
    System.out.println(
        "info triple=jdk"
            + System.getProperty("java.version", "?")
            + "/"
            + layout
            + "/"
            + System.getProperty("os.arch", "?"));
    check("platform.qualified-darwin64", layout.equals("darwin64"), "layout=" + layout);
    if (!layout.equals("darwin64")) {
      System.out.println("REFUSED: ReexecCheck qualifies darwin64 only; layout=" + layout);
      System.exit(1);
      return;
    }
    check(
        "parent.native-access",
        ReexecCheck.class.getModule().isNativeAccessEnabled(),
        "run with --enable-native-access=ALL-UNNAMED");
    String savedMarker = System.getProperty(MARKER);
    System.clearProperty(MARKER);
    if (savedMarker != null) {
      System.out.println("info cleared ambient marker " + MARKER + "=" + savedMarker);
    }
    try {
      surfacePin();
      argvPin();
      validationNegatives();
      hasXrsPin();
      capsDefaultsPin();
      tmpDirFallbackPin();
      Path fixtureDir =
          Files.createTempDirectory(
              Path.of(System.getProperty("java.io.tmpdir", "")), "reexec-check-");
      try {
        Fixtures fixtures = buildFixtures(fixtureDir);
        markedXrsContinueChild();
        forgedMarkerNoContinueChild();
        refusedProbeChild();
        execExitLeg(fixtures, 0);
        execExitLeg(fixtures, 7);
        execTermLeg(fixtures);
        forgedMarkerReexecLeg(fixtures);
      } finally {
        deleteRecursively(fixtureDir);
      }
    } finally {
      if (savedMarker == null) {
        System.clearProperty(MARKER);
      } else {
        System.setProperty(MARKER, savedMarker);
      }
    }
    System.out.println("ReexecCheck: " + passed + " passed, " + FAILURES.size() + " failed");
    if (!FAILURES.isEmpty()) {
      System.exit(1);
    }
  }

  private static void surfacePin() {
    Set<String> methods = new HashSet<>();
    for (Method m : Reexec.class.getDeclaredMethods()) {
      if (Modifier.isPublic(m.getModifiers())) {
        methods.add(m.getName());
      }
    }
    check("surface.methods", methods.equals(Set.of("ensureGrants")), "public=" + methods);
    Set<String> fields = new HashSet<>();
    for (Field f : Reexec.class.getDeclaredFields()) {
      if (Modifier.isPublic(f.getModifiers())) {
        fields.add(f.getName());
      }
    }
    check(
        "surface.fields", fields.equals(Set.of("CONTINUE_IN_PROCESS")), "public=" + fields);
    check(
        "surface.sentinel-value",
        Reexec.CONTINUE_IN_PROCESS == CONTINUE_EXPECTED,
        "value=" + Reexec.CONTINUE_IN_PROCESS);
    int publicCtors = 0;
    for (Constructor<?> c : Reexec.class.getConstructors()) {
      if (Modifier.isPublic(c.getModifiers())) {
        publicCtors++;
      }
    }
    check("surface.no-public-ctor", publicCtors == 0, "publicCtors=" + publicCtors);
    check(
        "surface.loader-unlisted",
        !Loader.RTS_ALLOWLIST.contains("ghcjvm/rts/Reexec"),
        "must stay launcher-internal");
  }

  private static void argvPin() {
    List<String> argv =
        Reexec.execArgv("<javaBin>", Path.of("/tmp/x/self.jar"), List.of("a b", "q\"q"));
    List<String> expected =
        List.of(
            "<javaBin>",
            "-Xrs",
            "-Dghcjvm.reexec.xrs=true",
            "-jar",
            "/tmp/x/self.jar",
            "a b",
            "q\"q");
    check("argv.exact-shape", argv.equals(expected), "argv=" + argv);
    boolean noGrantFlag =
        argv.stream().noneMatch(a -> a.contains("--enable-native-access"));
    check("argv.no-grant-flag", noGrantFlag, "argv=" + argv);
  }

  private static void validationNegatives() throws Exception {
    try {
      Reexec.ensureGrants(null, List.of());
      check("neg.null-jar", false, "expected NullPointerException, continued");
    } catch (NullPointerException e) {
      check("neg.null-jar", true, "");
    } catch (Throwable t) {
      check("neg.null-jar", false, "wrong throwable: " + t);
    }
    try {
      Reexec.ensureGrants(
          Path.of(System.getProperty("java.io.tmpdir", ""), "reexec-no-such.jar"), List.of());
      check("neg.missing-jar", false, "expected REFUSED, continued");
    } catch (IllegalStateException e) {
      check(
          "neg.missing-jar",
          e.getMessage() != null && e.getMessage().startsWith("REFUSED"),
          "wrong refusal: " + e.getMessage());
    } catch (Throwable t) {
      check("neg.missing-jar", false, "wrong throwable: " + t);
    }
    try {
      Reexec.ensureGrants(Path.of(System.getProperty("java.io.tmpdir", "")), null);
      check("neg.null-args", false, "expected NullPointerException, continued");
    } catch (NullPointerException e) {
      check("neg.null-args", true, "");
    } catch (Throwable t) {
      check("neg.null-args", false, "wrong throwable: " + t);
    }
    try {
      List<String> withNull = new ArrayList<>();
      withNull.add(null);
      Path realFile =
          Files.createTempFile(
              Path.of(System.getProperty("java.io.tmpdir", "")), "reexec-neg-", ".jar");
      try {
        Reexec.ensureGrants(realFile, withNull);
      } finally {
        Files.deleteIfExists(realFile);
      }
      check("neg.null-element", false, "expected REFUSED, continued");
    } catch (IllegalStateException e) {
      check(
          "neg.null-element",
          e.getMessage() != null && e.getMessage().contains("null element"),
          "wrong refusal: " + e.getMessage());
    } catch (Throwable t) {
      check("neg.null-element", false, "wrong throwable: " + t);
    }
  }

  /**
   * In-process default-caps pin: an empty selection gains both lease
   * defaults; each user-capped dimension suppresses only its own default
   * (never duplicated, never overridden). {@code -Xms} sizes the floor,
   * not the ceiling, so it never suppresses the heap default.
   */
  private static void capsDefaultsPin() {
    check(
        "caps.empty-gains-both",
        Reexec.withDefaultCaps(List.of())
            .equals(List.of("-Xmx1g", "-XX:ActiveProcessorCount=4")),
        "empty=" + Reexec.withDefaultCaps(List.of()));
    check(
        "caps.user-heap-wins",
        Reexec.withDefaultCaps(List.of("-Xmx2g"))
            .equals(List.of("-Xmx2g", "-XX:ActiveProcessorCount=4")),
        "heap=" + Reexec.withDefaultCaps(List.of("-Xmx2g")));
    check(
        "caps.user-cpu-wins",
        Reexec.withDefaultCaps(List.of("-XX:ActiveProcessorCount=8"))
            .equals(List.of("-XX:ActiveProcessorCount=8", "-Xmx1g")),
        "cpu=" + Reexec.withDefaultCaps(List.of("-XX:ActiveProcessorCount=8")));
    check(
        "caps.user-both-no-defaults",
        Reexec.withDefaultCaps(List.of("-Xmx2g", "-XX:ActiveProcessorCount=8"))
            .equals(List.of("-Xmx2g", "-XX:ActiveProcessorCount=8")),
        "both capped, want no defaults");
    check(
        "caps.xms-does-not-cap",
        Reexec.withDefaultCaps(List.of("-Xms512m"))
            .equals(List.of("-Xms512m", "-Xmx1g", "-XX:ActiveProcessorCount=4")),
        "xms=" + Reexec.withDefaultCaps(List.of("-Xms512m")));
    check(
        "caps.ram-percent-caps-heap",
        Reexec.withDefaultCaps(List.of("-XX:MaxRAMPercentage=50.0"))
            .equals(List.of("-XX:MaxRAMPercentage=50.0", "-XX:ActiveProcessorCount=4")),
        "ram%=" + Reexec.withDefaultCaps(List.of("-XX:MaxRAMPercentage=50.0")));
    check(
        "caps.invalid-selection-still-defaulted",
        Reexec.withDefaultCaps(List.of("-Xmxbanana", "-XX:ActiveProcessorCount=0"))
            .equals(
                List.of("-Xmxbanana", "-XX:ActiveProcessorCount=0", "-Xmx1g",
                    "-XX:ActiveProcessorCount=4")),
        "invalid forms never read as user caps");
  }

  /**
   * In-process tmpdir-fallback pin: explicit -D wins; else the owned
   * standard TMPDIR ships to the exec'd image (this JDK ignores $TMPDIR
   * otherwise); blank/relative/NUL values fall back to null (VM default).
   */
  private static void tmpDirFallbackPin() {
    check(
        "tmpdir.selected-wins",
        "/explicit".equals(Reexec.orOwnedTmpDir("/explicit", "/owned/tmp")),
        "explicit -D must win");
    check(
        "tmpdir.blank-selected-falls-through",
        "/owned/tmp".equals(Reexec.orOwnedTmpDir("  ", "/owned/tmp")),
        "blank selected must fall through");
    check(
        "tmpdir.owned-honored",
        "/owned/tmp".equals(Reexec.orOwnedTmpDir(null, "/owned/tmp")),
        "owned TMPDIR must ship");
    check("tmpdir.null-owned", Reexec.orOwnedTmpDir(null, null) == null, "want null");
    check("tmpdir.blank-owned", Reexec.orOwnedTmpDir(null, "  ") == null, "want null");
    check("tmpdir.relative-owned", Reexec.orOwnedTmpDir(null, "rel/tmp") == null, "want null");
    check(
        "tmpdir.nul-owned",
        Reexec.orOwnedTmpDir(null, "/owned/tmp\0evil") == null, "want null");
  }

  /**
   * In-process {@code hasXrs} pin: the parent runs WITHOUT {@code -Xrs}
   * (route is {@code --enable-native-access} only), so this must be false.
   * A forged in-process marker must NOT flip it (marker != proof).
   */
  private static void hasXrsPin() {
    check("xrs.parent-has-no-xrs", !Reexec.hasXrs(), "parent unexpectedly reports -Xrs");
    System.setProperty(MARKER, "true");
    try {
      check(
          "xrs.forged-marker-still-no-xrs",
          !Reexec.hasXrs(),
          "marker alone must never read as -Xrs");
    } finally {
      System.clearProperty(MARKER);
    }
  }

  /** Marker PLUS a real {@code -Xrs} continues in process (owned child). */
  private static void markedXrsContinueChild() throws Exception {
    List<String> argv =
        List.of(
            Reexec.javaBin(),
            "-Xrs",
            "--enable-native-access=ALL-UNNAMED",
            "-D" + MARKER + "=true",
            "-cp",
            System.getProperty("java.class.path", ""),
            "ghcjvm.rts.ReexecCheck",
            "continueProbe");
    Reaped r = spawn(argv, CHILD_TIMEOUT_SECONDS);
    check(
        "marker.continues",
        r.exit == 0,
        "exit=" + r.exit + " err=" + r.err);
    check("marker.continues.reaped", !r.alive, "child still alive");
  }

  /**
   * Forged marker WITHOUT {@code -Xrs} never continues: the child validates
   * (missing dummy jar) and halts 43 instead of exiting 0.
   */
  private static void forgedMarkerNoContinueChild() throws Exception {
    List<String> argv =
        List.of(
            Reexec.javaBin(),
            "--enable-native-access=ALL-UNNAMED",
            "-D" + MARKER + "=true",
            "-cp",
            System.getProperty("java.class.path", ""),
            "ghcjvm.rts.ReexecCheck",
            "continueProbe");
    Reaped r = spawn(argv, CHILD_TIMEOUT_SECONDS);
    check(
        "marker.forged-no-continue",
        r.exit == 43,
        "exit=" + r.exit + " (want 43: forged marker must not CONTINUE) err=" + r.err);
    check("marker.forged-no-continue.reaped", !r.alive, "child still alive");
  }

  // ---- fixtures ----

  private static final class Fixtures {
    final Path probeJar;
    final Path launcherJar;

    Fixtures(Path probeJar, Path launcherJar) {
      this.probeJar = probeJar;
      this.launcherJar = launcherJar;
    }
  }

  private static Fixtures buildFixtures(Path dir) throws Exception {
    Path srcDir = dir.resolve("src");
    Path clsDir = dir.resolve("classes");
    Files.createDirectories(srcDir);
    Files.createDirectories(clsDir);
    Path probeSrc = srcDir.resolve("Probe.java");
    Files.writeString(probeSrc, PROBE_SOURCE, StandardCharsets.UTF_8);
    compileProbe(probeSrc, clsDir, System.getProperty("java.class.path", ""));
    Map<String, byte[]> probeEntries = new TreeMap<>();
    try (var walk = Files.walk(clsDir)) {
      for (Path p : (Iterable<Path>) walk.filter(Files::isRegularFile).toList()) {
        probeEntries.put(
            clsDir.relativize(p).toString().replace('\\', '/'), Files.readAllBytes(p));
      }
    }
    check("fixture.probe-compiled", !probeEntries.isEmpty(), "no probe classes");
    probeEntries.put("ghcjvm/rts/Reexec.class", classBytes("/ghcjvm/rts/Reexec.class"));
    Path probeJar = dir.resolve("probe.jar");
    fixtureJar(probeJar, "probe.Probe", probeEntries);
    Map<String, byte[]> launcherEntries = new TreeMap<>();
    launcherEntries.put(
        "ghcjvm/rts/ReexecCheck.class", classBytes("/ghcjvm/rts/ReexecCheck.class"));
    launcherEntries.put("ghcjvm/rts/Reexec.class", classBytes("/ghcjvm/rts/Reexec.class"));
    Path launcherJar = dir.resolve("launcher.jar");
    fixtureJar(launcherJar, "ghcjvm.rts.ReexecCheck", launcherEntries);
    assertManifest(probeJar, "probe.Probe");
    assertManifest(launcherJar, "ghcjvm.rts.ReexecCheck");
    return new Fixtures(probeJar, launcherJar);
  }

  private static void assertManifest(Path jar, String mainClass) throws Exception {
    try (JarFile jf = new JarFile(jar.toFile())) {
      Manifest man = jf.getManifest();
      String grant = man == null ? null : man.getMainAttributes().getValue("Enable-Native-Access");
      String main = man == null ? null : man.getMainAttributes().getValue("Main-Class");
      check(
          "fixture.manifest-" + jar.getFileName(),
          "ALL-UNNAMED".equals(grant) && mainClass.equals(main),
          "grant=" + grant + " main=" + main);
    }
  }

  private static void compileProbe(Path srcFile, Path outDir, String classpath) throws Exception {
    javax.tools.JavaCompiler javac = javax.tools.ToolProvider.getSystemJavaCompiler();
    String[] argv =
        {"-cp", classpath, "-d", outDir.toString(), srcFile.toString()};
    if (javac != null) {
      ByteArrayOutputStream log = new ByteArrayOutputStream();
      int rc = javac.run(null, null, (OutputStream) log, argv);
      check("fixture.javac-inprocess", rc == 0, log.toString(StandardCharsets.UTF_8));
      if (rc != 0) {
        throw new IllegalStateException("in-process javac failed");
      }
      return;
    }
    String javacBin =
        Path.of(System.getProperty("java.home"), "bin", "javac").toString();
    List<String> cmd = new ArrayList<>();
    cmd.add(javacBin);
    cmd.addAll(Arrays.asList(argv));
    Reaped r = spawn(cmd, CHILD_TIMEOUT_SECONDS);
    check("fixture.javac-child", r.exit == 0, "err=" + r.err);
    if (r.exit != 0) {
      throw new IllegalStateException("javac child failed");
    }
  }

  private static byte[] classBytes(String resource) throws Exception {
    try (InputStream in = ReexecCheck.class.getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException("REFUSED: missing class resource " + resource);
      }
      return in.readAllBytes();
    }
  }

  private static void fixtureJar(Path jar, String mainClass, Map<String, byte[]> entries)
      throws Exception {
    Manifest man = new Manifest();
    Attributes attrs = man.getMainAttributes();
    attrs.put(Attributes.Name.MANIFEST_VERSION, "1.0");
    attrs.put(Attributes.Name.MAIN_CLASS, mainClass);
    attrs.putValue("Enable-Native-Access", "ALL-UNNAMED");
    try (JarOutputStream out = new JarOutputStream(Files.newOutputStream(jar), man)) {
      for (Map.Entry<String, byte[]> e : entries.entrySet()) {
        out.putNextEntry(new JarEntry(e.getKey()));
        out.write(e.getValue());
        out.closeEntry();
      }
    }
  }

  // ---- owned children ----

  private static final class Reaped {
    final int exit;
    final String out;
    final String err;
    final long pid;
    final boolean alive;

    Reaped(int exit, String out, String err, long pid, boolean alive) {
      this.exit = exit;
      this.out = out;
      this.err = err;
      this.pid = pid;
      this.alive = alive;
    }
  }

  private static Reaped spawn(List<String> argv, long timeoutSeconds) throws Exception {
    ProcessBuilder pb = new ProcessBuilder(argv);
    sanitizeEnv(pb.environment());
    pb.redirectOutput(ProcessBuilder.Redirect.PIPE);
    pb.redirectError(ProcessBuilder.Redirect.PIPE);
    Process p = pb.start();
    ByteArrayOutputStream outBuf = new ByteArrayOutputStream();
    ByteArrayOutputStream errBuf = new ByteArrayOutputStream();
    Thread drainOut = drainThread(p.getInputStream(), outBuf);
    Thread drainErr = drainThread(p.getErrorStream(), errBuf);
    boolean done;
    try {
      done = p.waitFor(timeoutSeconds, TimeUnit.SECONDS);
    } catch (InterruptedException e) {
      p.destroyForcibly();
      try {
        p.waitFor(30, TimeUnit.SECONDS);
      } catch (InterruptedException e2) {
        Thread.currentThread().interrupt();
      }
      Thread.currentThread().interrupt();
      throw new IllegalStateException("REFUSED: interrupted waiting for owned child", e);
    }
    if (!done) {
      p.destroyForcibly();
      p.waitFor(30, TimeUnit.SECONDS);
      drainOut.join(5000);
      drainErr.join(5000);
      throw new IllegalStateException(
          "REFUSED: owned child timed out after "
              + timeoutSeconds
              + "s and was killed: "
              + argv.get(0));
    }
    drainOut.join(10000);
    drainErr.join(10000);
    int exit = p.exitValue();
    return new Reaped(
        exit,
        outBuf.toString(StandardCharsets.UTF_8),
        errBuf.toString(StandardCharsets.UTF_8),
        p.pid(),
        p.isAlive());
  }

  private static Thread drainThread(InputStream in, OutputStream out) {
    Thread t =
        new Thread(
            () -> {
              try (in) {
                in.transferTo(out);
              } catch (Exception ignored) {
                // Drain best effort; the exit value is the verdict.
              }
            });
    t.setDaemon(true);
    t.start();
    return t;
  }

  /** Best-effort credential-strip for owned fixture children (PATH/JAVA_HOME kept). */
  private static void sanitizeEnv(Map<String, String> env) {
    env.keySet().removeIf(ReexecCheck::isCredentialVar);
  }

  private static boolean isCredentialVar(String key) {
    String k = key.toUpperCase(Locale.ROOT);
    if (k.endsWith("_TOKEN")
        || k.endsWith("_SECRET")
        || k.endsWith("_PASSWORD")
        || k.endsWith("_PASSWD")
        || k.endsWith("_PRIVATE_KEY")
        || k.endsWith("_API_KEY")
        || k.endsWith("_ACCESS_KEY")
        || k.startsWith("SECRET_")
        || k.startsWith("PASSWORD_")
        || k.contains("_SECRET_")
        || k.contains("_PASSWORD_")) {
      return true;
    }
    switch (k) {
      case "SECRET":
      case "AWS_ACCESS_KEY_ID":
      case "AWS_SECRET_ACCESS_KEY":
      case "AWS_SESSION_TOKEN":
      case "GITHUB_TOKEN":
      case "GH_TOKEN":
      case "NPM_TOKEN":
      case "CARGO_REGISTRY_TOKEN":
      case "SSH_AUTH_SOCK":
      case "SSH_AGENT_PID":
      case "GOOGLE_APPLICATION_CREDENTIALS":
        return true;
      default:
        return false;
    }
  }

  // ---- exec legs ----

  private static void refusedProbeChild() throws Exception {
    List<String> argv =
        List.of(
            Reexec.javaBin(),
            "-Xrs",
            "-D" + MARKER + "=true",
            "-cp",
            System.getProperty("java.class.path", ""),
            "ghcjvm.rts.ReexecCheck",
            "refusedProbe");
    Reaped r = spawn(argv, CHILD_TIMEOUT_SECONDS);
    check("refused.exit0-means-refused", r.exit == 0, "exit=" + r.exit + " err=" + r.err);
    check("refused.reaped", !r.alive, "child still alive");
  }

  private static List<String> trickyArgs(Path record, Path probeJar, String terminal) {
    List<String> args = new ArrayList<>();
    args.add("--record=" + record.toAbsolutePath());
    args.add("--selfjar=" + probeJar.toAbsolutePath());
    args.add("plain");
    args.add("with space");
    args.add("quote\"double");
    args.add("quote'single");
    args.add("back\\slash");
    args.add("");
    args.add("uni-héllo-✓-🎯");
    args.add("-Xrs");
    args.add("--enable-native-access=ALL-UNNAMED");
    args.add(terminal);
    return args;
  }

  private static void execExitLeg(Fixtures fixtures, int expected) throws Exception {
    Path dir = fixtures.probeJar.getParent();
    Path record = dir.resolve("record-exit" + expected + ".txt");
    Path pidfile = dir.resolve("pid-exit" + expected + ".txt");
    Files.deleteIfExists(record);
    Files.deleteIfExists(pidfile);
    List<String> forwarded = trickyArgs(record, fixtures.probeJar, "--exit=" + expected);
    List<String> argv = new ArrayList<>();
    argv.add(Reexec.javaBin());
    argv.add("-jar");
    argv.add(fixtures.launcherJar.toAbsolutePath().toString());
    argv.add("execProbe");
    argv.add("--probejar=" + fixtures.probeJar.toAbsolutePath());
    argv.add("--pidfile=" + pidfile.toAbsolutePath());
    argv.add("--");
    argv.addAll(forwarded);
    Reaped r = spawn(argv, CHILD_TIMEOUT_SECONDS);
    String leg = "exec.exit" + expected;
    check(leg + ".status", r.exit == expected, "exit=" + r.exit + " err=" + r.err);
    check(leg + ".reaped", !r.alive, "child still alive");
    assertExecRecord(leg, r, pidfile, record, forwarded);
  }

  private static void execTermLeg(Fixtures fixtures) throws Exception {
    Path dir = fixtures.probeJar.getParent();
    Path record = dir.resolve("record-term.txt");
    Path pidfile = dir.resolve("pid-term.txt");
    Files.deleteIfExists(record);
    Files.deleteIfExists(pidfile);
    List<String> forwarded = trickyArgs(record, fixtures.probeJar, "--termself");
    List<String> argv = new ArrayList<>();
    argv.add(Reexec.javaBin());
    argv.add("-jar");
    argv.add(fixtures.launcherJar.toAbsolutePath().toString());
    argv.add("execProbe");
    argv.add("--probejar=" + fixtures.probeJar.toAbsolutePath());
    argv.add("--pidfile=" + pidfile.toAbsolutePath());
    argv.add("--");
    argv.addAll(forwarded);
    Reaped r = spawn(argv, CHILD_TIMEOUT_SECONDS);
    check(
        "exec.term.status143",
        r.exit == 143,
        "exit=" + r.exit + " (darwin SIGTERM death surfaces 128+15) err=" + r.err);
    check("exec.term.reaped", !r.alive, "child still alive");
    assertExecRecord("exec.term", r, pidfile, record, forwarded);
  }

  /**
   * Forged-marker re-exec: the launcher starts WITH the marker but WITHOUT a
   * real {@code -Xrs}. Marker != proof, so it must still exec exactly once;
   * the post-exec image observes {@code -Xrs} (termination: the exec argv
   * always adds it) and continues. Same record assertions as the unmarked
   * legs, plus the forged-start proof (no {@code -Xrs} on the pre-exec
   * command line is structural: this argv carries only the marker flag).
   */
  private static void forgedMarkerReexecLeg(Fixtures fixtures) throws Exception {
    Path dir = fixtures.probeJar.getParent();
    Path record = dir.resolve("record-forged.txt");
    Path pidfile = dir.resolve("pid-forged.txt");
    Files.deleteIfExists(record);
    Files.deleteIfExists(pidfile);
    List<String> forwarded = trickyArgs(record, fixtures.probeJar, "--exit=0");
    List<String> argv = new ArrayList<>();
    argv.add(Reexec.javaBin());
    argv.add("-D" + MARKER + "=true");
    argv.add("-jar");
    argv.add(fixtures.launcherJar.toAbsolutePath().toString());
    argv.add("execProbe");
    argv.add("--probejar=" + fixtures.probeJar.toAbsolutePath());
    argv.add("--pidfile=" + pidfile.toAbsolutePath());
    argv.add("--");
    argv.addAll(forwarded);
    List<String> jvmFlags = argv.subList(0, argv.indexOf("-jar"));
    boolean preHasXrs = jvmFlags.contains("-Xrs");
    check(
        "exec.forged.pre-has-no-xrs",
        !preHasXrs,
        "forged JVM flags must not carry -Xrs (program args may): " + jvmFlags);
    Reaped r = spawn(argv, CHILD_TIMEOUT_SECONDS);
    String leg = "exec.forged";
    check(leg + ".status", r.exit == 0, "exit=" + r.exit + " err=" + r.err);
    check(leg + ".reaped", !r.alive, "child still alive");
    assertExecRecord(leg, r, pidfile, record, forwarded);
  }

  private static void assertExecRecord(
      String leg, Reaped r, Path pidfile, Path record, List<String> forwarded) throws Exception {
    check(leg + ".record-exists", Files.isRegularFile(record), "no record at " + record);
    if (!Files.isRegularFile(record)) {
      return;
    }
    String prePid = Files.readString(pidfile, StandardCharsets.UTF_8).trim();
    List<String> lines =
        Files.readAllLines(record, StandardCharsets.UTF_8);
    Map<String, String> fields = new TreeMap<>();
    List<String> gotArgs = new ArrayList<>();
    for (String line : lines) {
      if (line.startsWith("arg=")) {
        gotArgs.add(line.substring("arg=".length()));
      } else {
        int eq = line.indexOf('=');
        if (eq > 0) {
          fields.put(line.substring(0, eq), line.substring(eq + 1));
        }
      }
    }
    check(leg + ".pid-pre-equals-post", prePid.equals(fields.get("pid")),
        "pre=" + prePid + " post=" + fields.get("pid"));
    check(leg + ".pid-equals-observed",
        Long.toString(r.pid).equals(fields.get("pid")), "observed=" + r.pid);
    check(leg + ".grant-manifest", "true".equals(fields.get("nativeAccess")),
        "nativeAccess=" + fields.get("nativeAccess"));
    check(leg + ".marker", "true".equals(fields.get("marker")), "marker=" + fields.get("marker"));
    List<String> inputArgs =
        fields.get("inputArgs") == null
            ? List.of()
            : Arrays.asList(fields.get("inputArgs").split("\u001F", -1));
    long xrsCount = inputArgs.stream().filter("-Xrs"::equals).count();
    check(leg + ".xrs-once", xrsCount == 1, "inputArgs=" + inputArgs);
    check(
        leg + ".marker-flag",
        inputArgs.contains("-Dghcjvm.reexec.xrs=true"),
        "inputArgs=" + inputArgs);
    check(
        leg + ".no-grant-flag",
        inputArgs.stream().noneMatch(a -> a.contains("--enable-native-access")),
        "inputArgs=" + inputArgs);
    check(
        leg + ".no-reexec-loop",
        Integer.toString(CONTINUE_EXPECTED).equals(fields.get("reexec")),
        "reexec=" + fields.get("reexec"));
    check(leg + ".argv-exact", gotArgs.equals(forwarded),
        "got=" + gotArgs + " want=" + forwarded);
  }

  private static void deleteRecursively(Path dir) {
    List<Path> paths = new ArrayList<>();
    try (var walk = Files.walk(dir)) {
      walk.forEach(paths::add);
    } catch (Exception e) {
      return;
    }
    paths.sort(Comparator.reverseOrder());
    for (Path path : paths) {
      try {
        Files.deleteIfExists(path);
      } catch (Exception ignored) {
        // Best effort.
      }
    }
  }

  // ---- fixture probe source (compiled in-test; Reexec + JDK only) ----

  private static final String PROBE_SOURCE =
      """
      package probe;
      import java.lang.management.ManagementFactory;
      import java.nio.charset.StandardCharsets;
      import java.nio.file.Files;
      import java.nio.file.Path;
      import java.util.ArrayList;
      import java.util.List;
      public final class Probe {
        public static void main(String[] args) {
          try {
            run(args);
          } catch (Throwable t) {
            t.printStackTrace();
            Runtime.getRuntime().halt(41);
          }
        }
        static void run(String[] args) throws Exception {
          String record = null;
          String selfjar = null;
          Integer exit = null;
          boolean termself = false;
          for (String a : args) {
            if (a.startsWith("--record=")) {
              record = a.substring("--record=".length());
            } else if (a.startsWith("--selfjar=")) {
              selfjar = a.substring("--selfjar=".length());
            } else if (a.startsWith("--exit=")) {
              exit = Integer.parseInt(a.substring("--exit=".length()));
            } else if (a.equals("--termself")) {
              termself = true;
            }
          }
          if (record == null) {
            System.err.println("probe: missing --record");
            Runtime.getRuntime().halt(41);
          }
          String reexec = "skipped";
          if (selfjar != null) {
            int rc = ghcjvm.rts.Reexec.ensureGrants(Path.of(selfjar), List.of());
            reexec = Integer.toString(rc);
          }
          List<String> lines = new ArrayList<>();
          lines.add("pid=" + ProcessHandle.current().pid());
          lines.add("nativeAccess=" + Probe.class.getModule().isNativeAccessEnabled());
          lines.add("marker=" + System.getProperty("ghcjvm.reexec.xrs"));
          lines.add("inputArgs="
              + String.join("\\u001F",
                  ManagementFactory.getRuntimeMXBean().getInputArguments()));
          lines.add("reexec=" + reexec);
          for (String a : args) {
            lines.add("arg=" + a);
          }
          Files.write(Path.of(record),
              String.join("\\n", lines).getBytes(StandardCharsets.UTF_8));
          if (termself) {
            String killer = Files.isRegularFile(Path.of("/bin/kill"))
                ? "/bin/kill" : "/usr/bin/kill";
            Runtime.getRuntime().exec(new String[] {killer, "-TERM",
                Long.toString(ProcessHandle.current().pid())});
            Thread.sleep(10000);
            System.err.println("probe: STILL ALIVE after TERM");
            Runtime.getRuntime().halt(99);
          }
          if (exit != null) {
            System.exit(exit);
          }
        }
      }
      """;
}
