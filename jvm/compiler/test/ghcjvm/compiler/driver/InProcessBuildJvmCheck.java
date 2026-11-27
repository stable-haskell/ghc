// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.driver;

import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Arrays;
import java.util.Comparator;
import java.util.List;
import java.util.Map;

/**
 * Focused discriminators for the resident in-process build-JVM lane
 * (Batch 33 Slot 7A pixel-timeout mitigation).
 *
 * <p>Background: {@code profile_pixel_timeouts.py} attributes the
 * {@code PASS -> FAIL:COMPILE_TIMEOUT} clusters to multi-module cold
 * starts, and stage-B traces show the compiler stage paying a full
 * cold JVM per request even inside the "warm" resident worker
 * (binding-admission 1.6-3.4s cold vs ~0ms warm on the same 6KB
 * document). The in-process lane runs the exact child tool argv
 * through {@code Main.run}/{@code AssembleExecutable.run} in the
 * serving JVM, gated on {@code ghcjvm.driver.inProcessBuildJvm}.
 *
 * <ul>
 *   <li>regression: the gate defaults off (cold CLI keeps the
 *       subprocess route); full child argv stay exactly
 *       launcher-prefix + tool argv, so the in-process lane can never
 *       drift from what the child would receive.</li>
 *   <li>positive: the in-process compiler stage emits a byte-identical
 *       JAR to the cold child on a real JSTG document, even with a
 *       bogus {@code javaExe} (proving no subprocess is spawned), and
 *       {@code user.dir} is restored afterwards.</li>
 *   <li>negative: a document the child refuses (assembly without an
 *       entry record) fails closed in-process with the same exit
 *       code, and the host JVM survives every failing stage (no
 *       {@code System.exit} leak).</li>
 * </ul>
 *
 * <p>Run: {@code timeout 300 java -cp <rts>:<compiler>:<test-classes>
 * ghcjvm.compiler.driver.InProcessBuildJvmCheck <doc.jstg.json>}.
 * Every leg is bounded; any hang fails via the outer timeout.
 */
public final class InProcessBuildJvmCheck {
  private InProcessBuildJvmCheck() {}

  /** Launch directory, captured before any lane pins {@code user.dir}. */
  static Path launchDir;

  public static void main(String[] args) throws Exception {
    launchDir = Path.of(System.getProperty("user.dir"));
    if (args.length != 1) {
      System.err.println("usage: InProcessBuildJvmCheck <doc.jstg.json>");
      System.exit(2);
    }
    Path doc = Path.of(args[0]).toAbsolutePath();
    if (!Files.isRegularFile(doc)) {
      System.err.println("missing JSTG document: " + doc);
      System.exit(2);
    }
    Path scratch = Files.createTempDirectory("inprocess-check-");
    try {
      gateDefaultsOff();
      toolArgvMatchesChildSuffix(scratch);
      inProcessCompilerMatchesColdChild(doc, scratch);
      inProcessSurvivesRefusals(doc, scratch);
      System.out.println("InProcessBuildJvmCheck: 4/4 legs green");
    } finally {
      deleteTree(scratch);
    }
  }

  /**
   * Regression: unset (and garbage) property keeps the legacy
   * subprocess route; only the exact string {@code "true"} enables
   * the lane. Restores the ambient value afterwards.
   */
  static void gateDefaultsOff() {
    String ambient = System.getProperty(
        DriverPipeline.IN_PROCESS_BUILD_JVM_PROPERTY);
    try {
      System.clearProperty(DriverPipeline.IN_PROCESS_BUILD_JVM_PROPERTY);
      if (DriverPipeline.inProcessBuildJvm()) {
        throw new IllegalStateException("gate must default off");
      }
      System.setProperty(
          DriverPipeline.IN_PROCESS_BUILD_JVM_PROPERTY, "yes-please");
      if (DriverPipeline.inProcessBuildJvm()) {
        throw new IllegalStateException("gate must reject non-true values");
      }
      System.setProperty(DriverPipeline.IN_PROCESS_BUILD_JVM_PROPERTY, "true");
      if (!DriverPipeline.inProcessBuildJvm()) {
        throw new IllegalStateException("gate must honor \"true\"");
      }
    } finally {
      if (ambient == null) {
        System.clearProperty(DriverPipeline.IN_PROCESS_BUILD_JVM_PROPERTY);
      } else {
        System.setProperty(DriverPipeline.IN_PROCESS_BUILD_JVM_PROPERTY, ambient);
      }
    }
  }

  /**
   * Regression: the full child argv is exactly the legacy launcher
   * prefix followed by the tool argv the in-process lane runs, on both
   * lanes (compile-only and link) and with reference documents. A
   * future flag added to only one side breaks this leg instead of
   * silently diverging the lanes.
   */
  static void toolArgvMatchesChildSuffix(Path scratch) throws Exception {
    Resources resources = scratchResources(scratch);
    Path jar = scratch.resolve("p.jar").toAbsolutePath();
    Path doc = scratch.resolve("M.jstg.json").toAbsolutePath();
    Path ref = scratch.resolve("R.jstg.json").toAbsolutePath();
    for (boolean requireEntry : new boolean[] {false, true}) {
      List<Path> refs = requireEntry ? List.of() : List.of(ref);
      List<String> full = DriverPipeline.compileArgv(
          resources, jar, List.of(doc), refs, requireEntry, List.of());
      List<String> tool = DriverPipeline.compileToolArgv(
          jar, List.of(doc), refs, requireEntry);
      List<String> tail = full.subList(full.size() - tool.size(), full.size());
      if (!tail.equals(tool)) {
        throw new IllegalStateException(
            "compileArgv must end with compileToolArgv (requireEntry=" + requireEntry + ")");
      }
      if (!full.contains("ghcjvm.compiler.Main") || !tool.contains("--jar")) {
        throw new IllegalStateException("compile argv lost its entry markers");
      }
    }
    Path asmJar = scratch.resolve("p2.jar").toAbsolutePath();
    Path asmOut = scratch.resolve("b.jar").toAbsolutePath();
    List<String> fullAsm = DriverPipeline.assembleArgv(resources, asmJar, asmOut);
    List<String> toolAsm = DriverPipeline.assembleToolArgv(resources, asmJar, asmOut);
    List<String> tailAsm = fullAsm.subList(fullAsm.size() - toolAsm.size(), fullAsm.size());
    if (!tailAsm.equals(toolAsm)) {
      throw new IllegalStateException("assemble argv must end with assembleToolArgv");
    }
    if (!fullAsm.contains("ghcjvm.compiler.AssembleExecutable")
        || !toolAsm.contains("--out")) {
      throw new IllegalStateException("assembly argv lost its entry markers");
    }
  }

  /**
   * Positive: the in-process compiler stage emits a byte-identical JAR
   * to a real cold child compile of the same document, while running
   * with a bogus {@code javaExe} no subprocess could survive. Also
   * pins {@code user.dir} restoration.
   */
  static void inProcessCompilerMatchesColdChild(Path doc, Path scratch) throws Exception {
    Resources resources = childCompileResources(scratch);
    Resources bogusJava = bogusJavaExe(resources);
    Path coldJar = scratch.resolve("cold.jar");
    Path warmJar = scratch.resolve("warm.jar");
    String java = ProcessHandle.current().info().command().orElse("java");
    List<String> child = new java.util.ArrayList<>(DriverPipeline.compileArgv(
        resources, coldJar.toAbsolutePath(), List.of(doc), List.of(), false, List.of()));
    child.set(0, java);
    int cold = runChild(child, scratch);
    if (cold != 0) {
      throw new IllegalStateException("cold child compile failed: exit " + cold);
    }
    String beforeUserDir = System.getProperty("user.dir");
    Subprocess.Outcome warm = DriverPipeline.runCompilerInProcess(
        DriverPipeline.compileToolArgv(
            warmJar.toAbsolutePath(), List.of(doc), List.of(), false),
        bogusJava);
    if (warm.exit() != 0) {
      throw new IllegalStateException(
          "in-process compile failed with bogus javaExe: exit " + warm.exit()
              + "\nstderr tail: " + tail(warm.stderr()));
    }
    if (!System.getProperty("user.dir").equals(beforeUserDir)) {
      throw new IllegalStateException("in-process lane leaked user.dir");
    }
    byte[] coldBytes = Files.readAllBytes(coldJar);
    byte[] warmBytes = Files.readAllBytes(warmJar);
    if (!Arrays.equals(coldBytes, warmBytes)) {
      throw new IllegalStateException(
          "in-process jar differs from cold child jar (" + coldBytes.length
              + " vs " + warmBytes.length + " bytes)");
    }
    if (warm.timedOut() || warm.overCap() || warm.readersLingered()) {
      throw new IllegalStateException("in-process outcome must be clean, got " + warm);
    }
  }

  /**
   * Negative: an assembly the child refuses (no entry record in a
   * compile-only jar) fails closed in-process with the same exit code,
   * and the host JVM keeps serving afterwards (no exit leak).
   */
  static void inProcessSurvivesRefusals(Path doc, Path scratch) throws Exception {
    Resources resources = scratchResources(scratch);
    Path programJar = scratch.resolve("noentry.jar");
    Subprocess.Outcome compiled = DriverPipeline.runCompilerInProcess(
        DriverPipeline.compileToolArgv(
            programJar.toAbsolutePath(), List.of(doc), List.of(), false),
        bogusJavaExe(resources));
    if (compiled.exit() != 0) {
      throw new IllegalStateException(
          "fixture compile must succeed in-process, got " + compiled.exit());
    }
    Path building = scratch.resolve("out.jar");
    String java = ProcessHandle.current().info().command().orElse("java");
    List<String> toolAsm = DriverPipeline.assembleToolArgv(resources,
        programJar.toAbsolutePath(), building.toAbsolutePath());
    List<String> childAsm = new java.util.ArrayList<>(List.of(
        java, "-cp", absoluteClassPath(),
        "ghcjvm.compiler.AssembleExecutable"));
    childAsm.addAll(toolAsm);
    int coldRc = runChild(childAsm, scratch);
    Subprocess.Outcome warmAsm = DriverPipeline.runAssemblyInProcess(
        DriverPipeline.assembleToolArgv(resources, programJar.toAbsolutePath(),
            building.toAbsolutePath()),
        bogusJavaExe(resources));
    if (warmAsm.exit() == 0) {
      throw new IllegalStateException("entry-less assembly must refuse in-process");
    }
    if (warmAsm.exit() != coldRc) {
      throw new IllegalStateException(
          "in-process refusal rc " + warmAsm.exit()
              + " must match child rc " + coldRc);
    }
    // Host JVM alive: the gate still answers and a second compile works.
    gateDefaultsOff();
    Subprocess.Outcome again = DriverPipeline.runCompilerInProcess(
        DriverPipeline.compileToolArgv(
            scratch.resolve("again.jar").toAbsolutePath(),
            List.of(doc), List.of(), false),
        bogusJavaExe(resources));
    if (again.exit() != 0) {
      throw new IllegalStateException("host JVM did not survive failing stages");
    }
  }

  /** Minimal {@link Resources}: only {@code installHome} is live on this lane. */
  static Resources scratchResources(Path scratch) throws Exception {
    Path home = scratch.resolve("home").toAbsolutePath();
    Files.createDirectories(home);
    Path dummy = home.resolve("dummy");
    Files.createDirectories(home.resolve("tools"));
    Files.writeString(dummy, "x");
    return new Resources(
        home, dummy, Path.of("/nonexistent/java"), dummy, dummy, dummy,
        dummy, dummy, dummy, dummy, List.of(home.resolve("tools").toString()),
        dummy, List.of(new Resources.BootDoc(dummy, "0".repeat(64))),
        Map.<String, String>of());
  }

  /**
   * Resources wired to the real tool locations backing this JVM (via
   * code sources), so the cold child compiles the identical program
   * the in-process lane sees. {@code bcprovJar} stays a dummy entry:
   * {@code Main} never loads it and {@code java} ignores missing
   * {@code -cp} entries.
   */
  static Resources childCompileResources(Path scratch) throws Exception {
    Resources base = scratchResources(scratch);
    Path compilerLoc = codeSourceOf(ghcjvm.compiler.Main.class);
    Path rtsLoc = codeSourceOf(Class.forName("ghcjvm.rts.Abi"));
    Path javaExe = Path.of(
        ProcessHandle.current().info().command().orElse("java"));
    return new Resources(
        base.installHome(), base.frontendExe(), javaExe.toAbsolutePath(),
        compilerLoc, rtsLoc, base.bcprovJar(),
        base.rtsClasses(), base.nativeDir(), base.licensesDir(),
        base.validatorSchema(), base.frontendToolsDirs(), base.bootlibIndex(),
        base.bootDocs(), base.toolHashes());
  }

  static Path codeSourceOf(Class<?> cls) throws Exception {
    java.net.URL url = cls.getProtectionDomain().getCodeSource().getLocation();
    return Path.of(url.toURI()).toAbsolutePath();
  }

  static Resources bogusJavaExe(Resources resources) {
    return new Resources(
        resources.installHome(), resources.frontendExe(), Path.of("/nonexistent/java"),
        resources.compilerJar(), resources.rtsJar(), resources.bcprovJar(),
        resources.rtsClasses(), resources.nativeDir(), resources.licensesDir(),
        resources.validatorSchema(), resources.frontendToolsDirs(), resources.bootlibIndex(),
        resources.bootDocs(), resources.toolHashes());
  }

  /**
   * This JVM's classpath with every relative entry resolved against
   * the launch directory, so a child started from scratch still loads
   * the same classes (relative {@code -cp} entries otherwise resolve
   * against the child's cwd and the comparison tests nothing).
   */
  static String absoluteClassPath() {
    Path launch = launchDir != null ? launchDir
        : Path.of(System.getProperty("user.dir"));
    StringBuilder out = new StringBuilder();
    for (String entry : System.getProperty("java.class.path").split(
        java.io.File.pathSeparator, -1)) {
      if (out.length() > 0) {
        out.append(java.io.File.pathSeparator);
      }
      Path p = Path.of(entry);
      out.append(p.isAbsolute() ? p.toString()
          : launch.resolve(p).normalize().toString());
    }
    return out.toString();
  }

  static int runChild(List<String> argv, Path cwd) throws Exception {
    Process proc = new ProcessBuilder(argv).directory(cwd.toFile())
        .redirectErrorStream(false).start();
    String out = new String(proc.getInputStream().readAllBytes());
    String err = new String(proc.getErrorStream().readAllBytes());
    int rc = proc.waitFor();
    if (rc != 0) {
      System.err.println("child failed (" + rc + "): " + tail(err + out));
    }
    return rc;
  }

  static String tail(String text) {
    if (text == null) {
      return "";
    }
    return text.length() <= 500 ? text : text.substring(text.length() - 500);
  }

  static void deleteTree(Path root) throws Exception {
    if (!Files.exists(root)) {
      return;
    }
    try (var stream = Files.walk(root)) {
      for (Path p : stream.sorted(Comparator.reverseOrder()).toList()) {
        Files.deleteIfExists(p);
      }
    }
  }
}
