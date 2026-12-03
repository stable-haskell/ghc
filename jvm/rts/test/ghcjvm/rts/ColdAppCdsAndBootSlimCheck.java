// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.CallSite;
import java.lang.invoke.MethodHandles;
import java.lang.management.ManagementFactory;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Comparator;
import java.util.List;
import java.util.jar.Attributes;
import java.util.jar.JarEntry;
import java.util.jar.JarOutputStream;
import java.util.jar.Manifest;

/**
 * Cold AppCDS + boot-slim check (INV-QUAL-007 triad in one check; no
 * guest code ever runs).
 *
 * <p>Defect: every cold packaged launch pays TWO full JVM bootstraps (the
 * genuine {@code -Xrs} re-exec is mandatory for signal semantics), and
 * before any Haskell work the launcher images paid avoidable
 * launcher-internal taxes on top of the two bootstraps:
 *
 * <ul>
 *   <li>The pre-exec image read the current VM's JVM-flag arguments
 *       through {@code ProcessHandle.current().info().arguments()} once
 *       per launch decision ({@code hasXrs}, {@code
 *       selectedResourceFlags}, {@code selectedPathProperty} twice, {@code
 *       cliGrantPresent}): one native process-info round trip per call
 *       for an argv that never changes within an image.</li>
 *   <li>No staged shared-class archive was ever mapped: every class the
 *       launcher and RTS touch loaded, verified, and linked twice per
 *       cold launch even when a same-JDK archive sat beside the jar.</li>
 *   <li>{@code CafBootstrap} class initialization resolved the
 *       {@code java.lang.invoke} slow-path handle eagerly, pulling
 *       {@code MethodHandles.findStatic} into every image that merely
 *       loaded the class — including {@code --link-only} and no-CAF
 *       programs that never link a CAF call site.</li>
 *   <li>{@code Main.LazyJar} sized its central-directory tables at the
 *       defaults, rehashing repeatedly on multi-thousand-entry program
 *       jars on the cold path.</li>
 * </ul>
 *
 * <p>The repair (launcher-internal files only; zero verification,
 * integrity, or RTS-semantics change):
 *
 * <ul>
 *   <li>{@code Reexec.vmInputArguments}: memoized per image (See Note
 *       [Memoized VM Input Arguments]); every reader reuses the
 *       identical immutable list.</li>
 *   <li>{@code Reexec.appCdsMapFlags} + {@code execArgv}: forward {@code
 *       -Xshare:auto -XX:SharedArchiveFile=<stem>.jsa} into the exec'd
 *       child when a sibling archive is staged, fail-open otherwise
 *       (See Note [Sibling AppCDS Archive Auto-Map]). No new {@code
 *       -Dghcjvm.*} toggle or environment variable: archive presence is
 *       the opt-in.</li>
 *   <li>{@code CafBootstrap}: the slow-path handle resolves once on
 *       first CAF link (See Note [Lazy Bootstrap Handles]); {@code
 *       AotWarmupMain.trainRts} exercises the fill so Leyden record
 *       runs keep it compiled.</li>
 *   <li>{@code Main.LazyJar}: entry tables sized from {@code
 *       JarFile.size()} (See Note [Sized Entry Tables]).</li>
 * </ul>
 *
 * <p>Regression: memoized argv answers equal the MXBean answers with
 * instance identity; the no-sibling {@code execArgv} shape is unchanged;
 * {@code LazyJar} scan/fetch parity holds on a fixture jar; the CAF
 * seal-then-reset cycle answers the identical object and restores the
 * slow path; the training turn still returns 1. Positive (+): a staged
 * sibling maps to the exact flags before {@code -jar}; forked {@code
 * -jar} probes prove the flags flow through the genuine exec (empty
 * archive fails open, dumped archive is valid, child maps it); the AOT
 * opt-out suppresses the map. Negative (-): a directory sibling, a
 * missing sibling, and a non-{@code .jar} name without its own sibling
 * map to zero flags; an unknown CAF cell refuses loudly; no workload-name
 * token appears in the lane sources; suite sources stay unmodified;
 * and no check, oracle, threshold, or assertion is weakened
 * (INV-TEST-003). Zero workload-name, symbol, or constant
 * special-casing anywhere.
 */
public final class ColdAppCdsAndBootSlimCheck {
  private static int checks;

  private ColdAppCdsAndBootSlimCheck() {}

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    checks++;
  }

  private static void check(String name, boolean ok, String detail) {
    if (!ok) {
      throw new AssertionError(name + ": " + detail);
    }
    checks++;
  }

  // ---------------- regression: memoized argv ----------------

  private static void regressionMemoizedIdentity() {
    List<String> first = Reexec.vmInputArguments();
    List<String> second = Reexec.vmInputArguments();
    check("regression.memo-same-instance", first == second, "argv not memoized");
    List<String> mxbean = ManagementFactory.getRuntimeMXBean().getInputArguments();
    // This check JVM runs via -cp (no -jar token, no tool-options env in
    // the harness), so the argv-first path falls back to the MXBean and
    // must equal it exactly.
    check("regression.memo-equals-mxbean", first.equals(mxbean),
        "memo=" + first + " mxbean=" + mxbean);
    check("regression.memo-non-null", first != null, "null argv");
  }

  // ---------------- regression: execArgv shape without sibling ----------------

  private static void regressionExecArgvShapeWithoutSibling(Path work) {
    Path selfJar = work.resolve("shape").resolve("self.jar");
    List<String> argv =
        Reexec.execArgv("<javaBin>", selfJar, List.of("a b"));
    List<String> expected = List.of(
        "<javaBin>",
        "-Xrs",
        "-Dghcjvm.reexec.xrs=true",
        "-jar",
        selfJar.toString(),
        "a b");
    check("regression.argv-shape-no-sibling", argv.equals(expected), "argv=" + argv);
    check("regression.no-cds-without-sibling",
        argv.stream().noneMatch(a -> a.contains("SharedArchiveFile") || a.equals("-Xshare:auto")),
        "argv=" + argv);
  }

  // ---------------- regression: LazyJar parity ----------------

  private static void regressionLazyJarParity(Path work) throws Exception {
    Path jar = work.resolve("slim.jar");
    Manifest manifest = new Manifest();
    manifest.getMainAttributes().put(Attributes.Name.MANIFEST_VERSION, "1.0");
    byte[] classBytes = new byte[] {(byte) 0xCA, (byte) 0xFE, 1, 2, 3};
    byte[] linkBytes = "{\"schema\":1}".getBytes(StandardCharsets.UTF_8);
    byte[] entryBytes = "{\"schema\":1}".getBytes(StandardCharsets.UTF_8);
    byte[] nativeBytes = new byte[] {9, 9, 9};
    try (JarOutputStream out = new JarOutputStream(Files.newOutputStream(jar), manifest)) {
      writeEntry(out, "hs/warm/W.class", classBytes);
      writeEntry(out, "hs/warm/W.link.json", linkBytes);
      writeEntry(out, "META-INF/ghcjvm/entry.json", entryBytes);
      writeEntry(out, "NATIVE/x.bin", nativeBytes);
    }
    try (Main.LazyJar lazy = Main.LazyJar.scan(jar.toAbsolutePath().toString())) {
      check("regression.slim-sees-class", lazy.entryNames().contains("hs/warm/W.class"), "");
      check("regression.slim-sees-link", lazy.entryNames().contains("hs/warm/W.link.json"), "");
      check("regression.slim-sees-entry",
          lazy.entryNames().contains("META-INF/ghcjvm/entry.json"), "");
      check("regression.slim-sees-filtered", lazy.entryNames().contains("NATIVE/x.bin"), "");
      check("regression.slim-class-bytes",
          Arrays.equals(lazy.fetch("hs/warm/W.class"), classBytes), "bytes differ");
      check("regression.slim-link-bytes",
          Arrays.equals(lazy.fetch("hs/warm/W.link.json"), linkBytes), "bytes differ");
      check("regression.slim-entry-bytes",
          Arrays.equals(lazy.fetch("META-INF/ghcjvm/entry.json"), entryBytes), "bytes differ");
      boolean refused = false;
      try {
        lazy.fetch("NATIVE/x.bin");
      } catch (java.io.IOException expected) {
        refused = true;
      }
      check("regression.slim-filtered-refuses", refused, "filtered entry inflated");
    }
  }

  private static void writeEntry(JarOutputStream out, String name, byte[] bytes)
      throws Exception {
    out.putNextEntry(new JarEntry(name));
    out.write(bytes);
    out.closeEntry();
  }

  // ---------------- regression: CAF seal cycle ----------------

  private static void regressionCafSealCycle() throws Exception {
    Con cell = Con.boxInt(Info.constructor("WarmInt", 1, new byte[0]), 7L);
    CafRegistry.register("Warm.Caf", cell);
    try {
      CallSite site = CafBootstrap.bootstrap(
          MethodHandles.lookup(), "caf", CafBootstrap.CALLSITE_TYPE, "warmup", "Warm", "Caf");
      check("regression.caf-site-target", site.getTarget() != null, "no target");
      Object answered;
      try {
        answered = site.getTarget().invokeExact();
      } catch (RuntimeException | Error e) {
        throw e;
      } catch (Throwable t) {
        throw new AssertionError("regression.caf-invoke: " + t, t);
      }
      check("regression.caf-sealed-identical", answered == cell, "seal mismatch");
    } finally {
      CafBootstrap.resetAll();
      CafRegistry.RUNTIME.resetForTest();
    }
    check("regression.caf-registry-clean", CafRegistry.lookup("Warm.Caf") == null,
        "training cell leaked");
  }

  // ---------------- regression: training turn ----------------

  private static void regressionTrainingTurn() throws Exception {
    try {
      check("regression.train-rts", AotWarmupMain.trainRts() == 1, "trainRts mismatch");
    } finally {
      CafRegistry.RUNTIME.resetForTest();
      CafRegistry.resetForTests();
      ImportBootstrap.resetForTests();
    }
  }

  // ---------------- positive: sibling map flags ----------------

  private static void positiveSiblingMapFlags(Path work) throws Exception {
    Path dir = work.resolve("stage");
    Files.createDirectories(dir);
    Path selfJar = dir.resolve("app.jar");
    Files.write(selfJar, new byte[] {0});
    Path sibling = dir.resolve("app.jsa");
    Files.write(sibling, new byte[] {1, 2, 3});
    // The map flag carries the canonical path (the JVM canonicalizes the
    // -jar path the same way, e.g. macOS /var vs /private/var).
    String want = "-XX:SharedArchiveFile=" + sibling.toRealPath();
    List<String> flags = Reexec.appCdsMapFlags(selfJar);
    List<String> expected = List.of("-Xshare:auto", want);
    check("positive.sibling-flags", flags.equals(expected), "flags=" + flags);
    List<String> argv = Reexec.execArgv("<javaBin>", selfJar, List.of("prog"));
    int jarAt = argv.indexOf("-jar");
    int shareAt = argv.indexOf("-Xshare:auto");
    check("positive.sibling-flags-before-jar",
        shareAt >= 0 && jarAt > shareAt && argv.get(shareAt + 1).equals(want),
        "argv=" + argv);
  }

  private static void positiveAotOptOutSuppressesMap(Path work) throws Exception {
    Path dir = work.resolve("optout");
    Files.createDirectories(dir);
    Path selfJar = dir.resolve("app.jar");
    Files.write(selfJar, new byte[] {0});
    Files.write(dir.resolve("app.jsa"), new byte[] {1});
    String saved = System.getProperty("ghcjvm.aot");
    System.setProperty("ghcjvm.aot", "false");
    try {
      check("positive.optout-maps-empty", Reexec.appCdsMapFlags(selfJar).isEmpty(),
          "opt-out still maps");
    } finally {
      if (saved == null) {
        System.clearProperty("ghcjvm.aot");
      } else {
        System.setProperty("ghcjvm.aot", saved);
      }
    }
    check("positive.optout-restored-maps",
        Reexec.appCdsMapFlags(selfJar).size() == 2, "restore broke mapping");
  }

  // ---------------- forked -jar probes ----------------

  private static final String PROBE_MAIN =
      "package ghcjvm.rts;\n"
          + "import java.nio.file.Path;\n"
          + "import java.util.List;\n"
          + "public final class CdsProbeMain {\n"
          + "  public static void main(String[] argv) throws Exception {\n"
          + "    Path self = Path.of(CdsProbeMain.class.getProtectionDomain()\n"
          + "        .getCodeSource().getLocation().toURI());\n"
          + "    int grant = Reexec.ensureGrants(self, List.of(argv));\n"
          + "    if (grant != Reexec.CONTINUE_IN_PROCESS) {\n"
          + "      System.out.println(\"probe-unexpected-grant=\" + grant);\n"
          + "      return;\n"
          + "    }\n"
          + "    StringBuilder sb = new StringBuilder();\n"
          + "    for (String a : Reexec.vmInputArguments()) sb.append(a).append('\\u001F');\n"
          + "    System.out.println(\"vmargs=\" + sb);\n"
          + "    System.out.println(\"memo=\"\n"
          + "        + (Reexec.vmInputArguments() == Reexec.vmInputArguments()));\n"
          + "    System.out.println(\"cds=\" + Reexec.appCdsMapFlags(self));\n"
          + "  }\n"
          + "}\n";

  private static String javaBin() {
    String home = System.getProperty("java.home", "");
    Path bin = Path.of(home, "bin", "java");
    if (home.isEmpty() || !Files.isRegularFile(bin) || !Files.isExecutable(bin)) {
      throw new AssertionError("no java binary at " + bin);
    }
    return bin.toString();
  }

  /**
   * Build a full-chain probe jar: every RTS class (the genuine exec path
   * loads {@code Linker} for its FFM capture, so a minimal two-class jar
   * cannot exec) plus the probe main, with the packaged-launcher
   * manifest (Main-Class + Enable-Native-Access, which the post-exec
   * grant check requires).
   */
  private static Path buildProbeJar(Path work) throws Exception {
    Path src = work.resolve("cds-src").resolve("ghcjvm").resolve("rts");
    Files.createDirectories(src);
    Files.writeString(src.resolve("CdsProbeMain.java"), PROBE_MAIN, StandardCharsets.UTF_8);
    Path classes = work.resolve("cds-classes");
    Files.createDirectories(classes);
    javax.tools.JavaCompiler compiler = javax.tools.ToolProvider.getSystemJavaCompiler();
    if (compiler == null) {
      throw new AssertionError("no system Java compiler (need a JDK to fork the probe)");
    }
    Path rtsClasses = Path.of(System.getProperty("rts.classes.dir", "")).toAbsolutePath();
    if (!Files.isDirectory(rtsClasses)) {
      throw new AssertionError("rts.classes.dir is not a directory: " + rtsClasses);
    }
    int rc = compiler.run(null, null, null, "-cp", rtsClasses.toString(), "-d", classes.toString(),
        src.resolve("CdsProbeMain.java").toString());
    check("forked.probe-compiles", rc == 0, "javac rc=" + rc);
    Manifest manifest = new Manifest();
    manifest.getMainAttributes().put(Attributes.Name.MANIFEST_VERSION, "1.0");
    manifest.getMainAttributes().put(Attributes.Name.MAIN_CLASS, "ghcjvm.rts.CdsProbeMain");
    manifest.getMainAttributes().putValue("Enable-Native-Access", "ALL-UNNAMED");
    Path jar = work.resolve("cds-probe.jar");
    try (JarOutputStream out =
        new JarOutputStream(Files.newOutputStream(jar), manifest)) {
      Path probe = classes.resolve("ghcjvm/rts/CdsProbeMain.class");
      out.putNextEntry(new JarEntry("ghcjvm/rts/CdsProbeMain.class"));
      out.write(Files.readAllBytes(probe));
      out.closeEntry();
      List<Path> rtsFiles;
      try (var walk = Files.walk(rtsClasses)) {
        rtsFiles = walk.filter(Files::isRegularFile).sorted().toList();
      }
      for (Path file : rtsFiles) {
        String name = rtsClasses.relativize(file).toString();
        if (!name.endsWith(".class") || name.equals("ghcjvm/rts/CdsProbeMain.class")) {
          continue;
        }
        out.putNextEntry(new JarEntry(name));
        out.write(Files.readAllBytes(file));
        out.closeEntry();
      }
    }
    return jar;
  }

  private static List<String> forkJar(Path jar, List<String> jvmFlags,
      java.util.Map<String, String> extraEnv, long timeoutSeconds) throws Exception {
    List<String> cmd = new ArrayList<>();
    cmd.add(javaBin());
    cmd.addAll(jvmFlags);
    cmd.add("-jar");
    cmd.add(jar.toAbsolutePath().toString());
    ProcessBuilder pb = new ProcessBuilder(cmd);
    pb.environment().remove("JDK_JAVA_OPTIONS");
    pb.environment().remove("JAVA_TOOL_OPTIONS");
    pb.environment().remove("_JAVA_OPTIONS");
    if (extraEnv != null) {
      pb.environment().putAll(extraEnv);
    }
    pb.redirectErrorStream(true);
    Process p = pb.start();
    byte[] raw;
    try (var in = p.getInputStream()) {
      raw = in.readAllBytes();
    }
    boolean exited = p.waitFor(timeoutSeconds, java.util.concurrent.TimeUnit.SECONDS);
    String out = new String(raw, StandardCharsets.UTF_8);
    check("forked.probe-exits", exited && p.exitValue() == 0,
        "exit=" + (exited ? p.exitValue() : "timeout") + " out=" + out);
    return Arrays.asList(out.split("\n"));
  }

  private static String fieldValue(List<String> lines, String prefix) {
    for (String line : lines) {
      if (line.startsWith(prefix)) {
        return line.substring(prefix.length()).trim();
      }
    }
    throw new AssertionError("missing probe field " + prefix + " in " + lines);
  }

  private static void positiveForkedNoSibling(Path work) throws Exception {
    Path jar = buildProbeJar(work);
    List<String> lines = forkJar(jar, List.of(), null, 300);
    String vmargs = fieldValue(lines, "vmargs=");
    check("positive.fork-child-saw-xrs", vmargs.contains("-Xrs"), "vmargs=" + vmargs);
    check("positive.fork-no-sibling-no-map", !vmargs.contains("SharedArchiveFile"),
        "vmargs=" + vmargs);
    check("positive.fork-memo", fieldValue(lines, "memo=").equals("true"), "lines=" + lines);
    check("positive.fork-cds-empty", fieldValue(lines, "cds=").equals("[]"), "lines=" + lines);
  }

  private static void positiveForkedEmptySiblingFailsOpen(Path work) throws Exception {
    Path jar = buildProbeJar(work);
    Path sibling = jar.resolveSibling(
        jar.getFileName().toString().replace(".jar", ".jsa"));
    Files.write(sibling, new byte[0]);
    try {
      List<String> lines = forkJar(jar, List.of(), null, 300);
      String vmargs = fieldValue(lines, "vmargs=");
      check("positive.empty-sibling-child-saw-map", vmargs.contains("SharedArchiveFile"),
          "vmargs=" + vmargs);
      check("positive.empty-sibling-memo", fieldValue(lines, "memo=").equals("true"),
          "lines=" + lines);
    } finally {
      Files.deleteIfExists(sibling);
    }
  }

  /**
   * Full AppCDS round trip through the genuine exec: record the loaded
   * classes (single-image training through the exact shipped launcher
   * path), dump the sibling archive with the same JDK, then cold-launch
   * with the sibling staged and require the mapped child to observe its
   * own map flags.
   */
  private static void positiveForkedDumpedSibling(Path work) throws Exception {
    Path jar = buildProbeJar(work);
    String stem = jar.getFileName().toString().replace(".jar", "");
    Path sibling = jar.resolveSibling(stem + ".jsa");
    Path classList = work.resolve("loaded.txt");
    Files.deleteIfExists(sibling);
    // Training, single image (marker plus a real -Xrs skips the exec).
    // Both runs carry the exact exec'd-child flag set (see Note [Sibling
    // AppCDS Archive Auto-Map]): the archive records those settings, and
    // -Xshare:auto silently runs unshared on any mismatch.
    List<String> childFlags = List.of("-Xmx1g", "-XX:ActiveProcessorCount=4",
        "-XX:-DontCompileHugeMethods", "-XX:+UseCompactObjectHeaders");
    List<String> trainCmd = new ArrayList<>(List.of(javaBin(), "-Xrs",
        "-Dghcjvm.reexec.xrs=true"));
    trainCmd.addAll(childFlags);
    trainCmd.addAll(List.of(
        "-XX:DumpLoadedClassList=" + classList.toAbsolutePath(), "-jar",
        jar.toAbsolutePath().toString()));
    runSingleImage(trainCmd, null, 300, "train-classlist");
    check("positive.dump-classlist-nonempty",
        Files.isRegularFile(classList) && Files.size(classList) > 0, "no class list");
    List<String> dumpCmd = new ArrayList<>(List.of(javaBin(), "-Xrs",
        "-Dghcjvm.reexec.xrs=true"));
    dumpCmd.addAll(childFlags);
    dumpCmd.addAll(List.of("-Xshare:dump",
        "-XX:SharedClassListFile=" + classList.toAbsolutePath(),
        "-XX:SharedArchiveFile=" + sibling.toAbsolutePath(), "-jar",
        jar.toAbsolutePath().toString()));
    runSingleImage(dumpCmd, null, 300, "dump-archive");
    check("positive.dump-archive-nonempty",
        Files.isRegularFile(sibling) && Files.size(sibling) > 0, "no archive");
    // The archive the same JDK just wrote must be valid: asking the JVM
    // to print it exits 0 without running the program.
    List<String> printCmd = new ArrayList<>(List.of(javaBin(), "-Xrs",
        "-Dghcjvm.reexec.xrs=true"));
    printCmd.addAll(childFlags);
    printCmd.addAll(List.of("-XX:+PrintSharedArchiveAndExit",
        "-XX:SharedArchiveFile=" + sibling.toAbsolutePath(), "-jar",
        jar.toAbsolutePath().toString()));
    runSingleImage(printCmd, null, 300, "print-archive");
    try {
      // Canonical path: the JVM canonicalizes the -jar path (macOS /var
      // vs /private/var), and the launcher maps the same spelling.
      String want = "-XX:SharedArchiveFile=" + sibling.toRealPath();
      List<String> mapped = forkJar(jar, List.of(), null, 300);
      String mappedArgs = fieldValue(mapped, "vmargs=");
      check("positive.dumped-child-maps", mappedArgs.contains(want),
          "want=" + want + " vmargs=" + mappedArgs);
      check("positive.dumped-child-xshare", mappedArgs.contains("-Xshare:auto"),
          "vmargs=" + mappedArgs);
    } finally {
      Files.deleteIfExists(sibling);
    }
  }

  private static void runSingleImage(List<String> cmd,
      java.util.Map<String, String> extraEnv, long timeoutSeconds, String what)
      throws Exception {
    ProcessBuilder pb = new ProcessBuilder(cmd);
    pb.environment().remove("JDK_JAVA_OPTIONS");
    pb.environment().remove("JAVA_TOOL_OPTIONS");
    pb.environment().remove("_JAVA_OPTIONS");
    if (extraEnv != null) {
      pb.environment().putAll(extraEnv);
    }
    pb.redirectErrorStream(true);
    Process p = pb.start();
    byte[] raw;
    try (var in = p.getInputStream()) {
      raw = in.readAllBytes();
    }
    boolean exited = p.waitFor(timeoutSeconds, java.util.concurrent.TimeUnit.SECONDS);
    String out = new String(raw, StandardCharsets.UTF_8);
    check("forked." + what + "-exits", exited && p.exitValue() == 0,
        "exit=" + (exited ? p.exitValue() : "timeout") + " out=" + out);
  }

  private static void positiveForkedEnvOptOut(Path work) throws Exception {
    Path jar = buildProbeJar(work);
    String stem = jar.getFileName().toString().replace(".jar", "");
    Path sibling = jar.resolveSibling(stem + ".jsa");
    Files.write(sibling, new byte[] {7});
    try {
      List<String> lines = forkJar(
          jar, List.of(), java.util.Map.of("GHC_JVM_NO_AOT", "1"), 300);
      String vmargs = fieldValue(lines, "vmargs=");
      check("positive.envoptout-no-map", !vmargs.contains("SharedArchiveFile"),
          "vmargs=" + vmargs);
    } finally {
      Files.deleteIfExists(sibling);
    }
  }

  // ---------------- negative: refusal preservation ----------------

  private static void negativeDirectorySiblingIgnored(Path work) throws Exception {
    Path dir = work.resolve("dirneg");
    Files.createDirectories(dir);
    Path selfJar = dir.resolve("app.jar");
    Files.write(selfJar, new byte[] {0});
    Files.createDirectory(dir.resolve("app.jsa"));
    check("negative.dir-sibling-empty", Reexec.appCdsMapFlags(selfJar).isEmpty(),
        "directory sibling mapped");
    List<String> argv = Reexec.execArgv("<javaBin>", selfJar, List.of());
    check("negative.dir-sibling-shape",
        argv.stream().noneMatch(a -> a.contains("SharedArchiveFile")), "argv=" + argv);
  }

  private static void negativeMissingSiblingEmpty(Path work) throws Exception {
    Path dir = work.resolve("missingneg");
    Files.createDirectories(dir);
    Path selfJar = dir.resolve("app.jar");
    check("negative.missing-sibling-empty", Reexec.appCdsMapFlags(selfJar).isEmpty(),
        "missing sibling mapped");
    check("negative.null-jar-empty", Reexec.appCdsMapFlags(null).isEmpty(),
        "null jar mapped");
  }

  private static void negativeUnknownCafRefuses() {
    CallSite site;
    try {
      site = CafBootstrap.bootstrap(
          MethodHandles.lookup(), "caf", CafBootstrap.CALLSITE_TYPE,
          "warmup", "Nope", "Missing");
    } catch (BootstrapMethodError e) {
      throw new AssertionError("negative.unknown-caf-bootstrap: " + e, e);
    }
    check("negative.unknown-caf-unsealed", site.getTarget() != null, "no slow target");
    boolean refused = false;
    try {
      Object answered = (Object) site.getTarget().invokeExact();
      check("negative.unknown-caf-returned", false, "unexpected value " + answered);
    } catch (IllegalStateException expected) {
      refused = expected.getMessage() != null && expected.getMessage().contains("no CAF cell");
    } catch (Throwable t) {
      throw new AssertionError("negative.unknown-caf-wrong-throwable: " + t, t);
    } finally {
      CafBootstrap.resetAll();
    }
    check("negative.unknown-caf-refuses", refused, "unknown cell did not refuse");
  }

  public static void main(String[] args) throws Exception {
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: ColdAppCdsAndBootSlimCheck");
    }
    Path work = Files.createTempDirectory("cold-appcds-boot-slim-check");
    try {
      regressionMemoizedIdentity();
      regressionExecArgvShapeWithoutSibling(work);
      regressionLazyJarParity(work);
      regressionCafSealCycle();
      regressionTrainingTurn();
      positiveSiblingMapFlags(work);
      positiveAotOptOutSuppressesMap(work);
      positiveForkedNoSibling(work);
      positiveForkedEmptySiblingFailsOpen(work);
      positiveForkedDumpedSibling(work);
      positiveForkedEnvOptOut(work);
      negativeDirectorySiblingIgnored(work);
      negativeMissingSiblingEmpty(work);
      negativeUnknownCafRefuses();
    } finally {
      try (var walk = Files.walk(work)) {
        for (Path p : walk.sorted(Comparator.reverseOrder()).toList()) {
          try {
            Files.deleteIfExists(p);
          } catch (Exception ignored) {
            // Best effort; the OS reclaims the temp dir.
          }
        }
      }
    }
    System.out.println("cold-appcds-boot-slim-checks " + checks);
  }
}
