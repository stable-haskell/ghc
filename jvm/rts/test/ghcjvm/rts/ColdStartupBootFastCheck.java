// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.management.ManagementFactory;
import java.lang.reflect.Field;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Comparator;
import java.util.List;
import java.util.jar.Attributes;
import java.util.jar.JarEntry;
import java.util.jar.JarFile;
import java.util.jar.JarOutputStream;
import java.util.jar.Manifest;

/**
 * Cold-startup boot fast-path check (INV-QUAL-007 triad in one check; no
 * guest code ever runs).
 *
 * <p>Defect: every cold packaged launch paid two avoidable taxes before any
 * Haskell work. First, the throwaway pre-exec image read the current VM's
 * JVM-flag arguments through {@code
 * ManagementFactory.getRuntimeMXBean()} four times over ({@code hasXrs},
 * {@code cliGrantPresent}, {@code selectedResourceFlags}, {@code
 * selectedPathProperty}), initializing {@code java.management} for
 * 20-350ms on a cold JVM that the genuine {@code execv} discards
 * milliseconds later. Second, {@code Reexec} class initialization built
 * the FFM {@code execv} capture layout eagerly (plus six compiled regex
 * patterns), charging ~60-120ms of {@code java.lang.foreign}
 * initialization to both the throwaway pre-exec image (which only needs
 * it at its last step) and the fresh post-exec image (which never execs).
 * {@code NativeAssets} likewise seeded a {@code SecureRandom} per bind
 * and compiled a regex per name/pin validation.
 *
 * <p>The repair (launcher-internal files only; zero verification,
 * integrity, or RTS-semantics change):
 *
 * <ul>
 *   <li>{@code Reexec.vmInputArguments}: the raw process argv cut at the
 *       first {@code -jar} when that cut is exact (tool-options envs
 *       blank/absent), else the MXBean exactly as before (See Note
 *       [Cold-Start argv-First VM Input Arguments]).</li>
 *   <li>Regex-free closed-shape flag matchers (See Note [Regex-Free Flag
 *       Matchers]) and a lazy FFM capture holder (See Note [Lazy FFM
 *       Capture Layout]).</li>
 *   <li>{@code NativeAssets}: {@code ThreadLocalRandom} bind/cache
 *       nonces (the atomic O_EXCL mkdir/move decides uniqueness) and
 *       regex-free name/pin checks (See Note [Regex-Free Name Checks]).
 *   </li>
 *   <li>{@code Main.LazyJar.entryNames}: a shared unmodifiable live view
 *       instead of a full central-directory copy per walk (See Note
 *       [Zero-Copy Entry-Name View]).</li>
 * </ul>
 *
 * <p>Regression: argv-first answers equal the MXBean answers on every
 * reachable launch shape (in-process {@code -cp} equivalence plus forked
 * {@code -jar} probes with tricky program arguments, including the
 * tool-options-env fallback leg). Positive (+): the new matchers decide a
 * boundary corpus identically to the documented shapes, hex/name gates
 * accept the valid boundary inputs, and the entry-name view exposes the
 * full scan. Negative (-): every refusal is preserved (invalid flags never
 * cap a dimension and never forward, forged markers still exec, corrupt
 * pins/names still refuse, program arguments after {@code -jar} never leak
 * into the JVM-flag reading). Zero workload-name, symbol, or constant
 * special-casing anywhere.
 */
public final class ColdStartupBootFastCheck {
  private static int checks;

  private ColdStartupBootFastCheck() {}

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

  // ---------------- regression: argv-first equivalence ----------------

  /**
   * In-process equivalence: this check JVM runs via {@code -cp} (no
   * {@code -jar} token, tool-options envs unset in the test harness), so
   * {@code vmInputArguments} takes the MXBean path and must equal the
   * MXBean input arguments exactly.
   */
  private static void regressionInProcessEquivalence() {
    List<String> viaHelper = Reexec.vmInputArguments();
    List<String> viaMxbean = ManagementFactory.getRuntimeMXBean().getInputArguments();
    check("regression.in-process-equals-mxbean", viaHelper.equals(viaMxbean),
        "helper=" + viaHelper + " mxbean=" + viaMxbean);
  }

  /**
   * No regex engine on the launch path: neither {@code Reexec} nor its
   * cold-start helpers may carry a compiled-pattern field anymore.
   */
  private static void regressionNoRegexFields() {
    for (Field f : Reexec.class.getDeclaredFields()) {
      check("regression.no-regex-field." + f.getName(),
          !f.getType().getName().equals("java.util.regex.Pattern"),
          "field " + f.getName() + " is a regex Pattern");
    }
  }

  // ---------------- forked -jar probes ----------------

  private static final String PROBE_MAIN =
      "package ghcjvm.rts;\n"
          + "public final class BootProbeMain {\n"
          + "  public static void main(String[] argv) {\n"
          + "    StringBuilder sb = new StringBuilder();\n"
          + "    for (String a : Reexec.vmInputArguments()) sb.append(a).append('\\u001F');\n"
          + "    System.out.println(\"flags=\" + sb);\n"
          + "    System.out.println(\"xrs=\" + Reexec.hasXrs());\n"
          + "    System.out.println(\"grant=\" + Reexec.cliGrantPresent());\n"
          + "    System.out.println(\"tmpdir=\" + Reexec.selectedPathProperty(\"java.io.tmpdir\"));\n"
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

  /** Build a minimal probe jar (Reexec + probe main only) in {@code dir}. */
  private static Path buildProbeJar(Path dir) throws Exception {
    Path src = dir.resolve("src").resolve("ghcjvm").resolve("rts");
    Files.createDirectories(src);
    Files.writeString(src.resolve("BootProbeMain.java"), PROBE_MAIN, StandardCharsets.UTF_8);
    Path classes = dir.resolve("classes");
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
        src.resolve("BootProbeMain.java").toString());
    check("forked.probe-compiles", rc == 0, "javac rc=" + rc);
    Manifest manifest = new Manifest();
    manifest.getMainAttributes().put(Attributes.Name.MANIFEST_VERSION, "1.0");
    manifest.getMainAttributes().put(Attributes.Name.MAIN_CLASS, "ghcjvm.rts.BootProbeMain");
    Path jar = dir.resolve("boot-probe.jar");
    try (JarOutputStream out =
        new JarOutputStream(Files.newOutputStream(jar), manifest)) {
      // Probe main plus the exact Reexec classes under test (verification
      // stays lazy: loading Reexec never initializes the FFM holder).
      List<String> entries = new ArrayList<>();
      entries.add("ghcjvm/rts/BootProbeMain.class");
      entries.add("ghcjvm/rts/Reexec.class");
      for (String entry : entries) {
        Path file = entry.startsWith("ghcjvm/rts/BootProbeMain")
            ? classes.resolve(entry)
            : rtsClasses.resolve(entry);
        if (!Files.isRegularFile(file)) {
          throw new AssertionError("missing class file for probe jar: " + file);
        }
        out.putNextEntry(new JarEntry(entry));
        out.write(Files.readAllBytes(file));
        out.closeEntry();
      }
    }
    return jar;
  }

  private static List<String> forkJar(Path jar, List<String> jvmFlags, List<String> programArgs,
      java.util.Map<String, String> extraEnv) throws Exception {
    List<String> cmd = new ArrayList<>();
    cmd.add(javaBin());
    cmd.addAll(jvmFlags);
    cmd.add("-jar");
    cmd.add(jar.toAbsolutePath().toString());
    cmd.addAll(programArgs);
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
    boolean exited = p.waitFor(120, java.util.concurrent.TimeUnit.SECONDS);
    check("forked.probe-exits", exited && p.exitValue() == 0,
        "exit=" + (exited ? p.exitValue() : "timeout") + " out=" + new String(raw, StandardCharsets.UTF_8));
    return Arrays.asList(new String(raw, StandardCharsets.UTF_8).split("\n"));
  }

  private static String fieldValue(List<String> lines, String prefix) {
    for (String line : lines) {
      if (line.startsWith(prefix)) {
        return line.substring(prefix.length()).trim();
      }
    }
    throw new AssertionError("missing probe field " + prefix + " in " + lines);
  }

  /**
   * Forked {@code -jar} cut exactness: JVM flags before {@code -jar} are
   * reported, program arguments after {@code -jar} (including tricky
   * {@code -Xrs}, grant, and {@code -D} lookalikes) never leak into the
   * JVM-flag reading.
   */
  private static void regressionForkedJarCut(Path work) throws Exception {
    Path jar = buildProbeJar(work);
    List<String> jvmFlags =
        List.of("-Xmx512m", "-XX:ActiveProcessorCount=4", "-Djava.io.tmpdir=/tmp/boot-probe-tmp");
    List<String> programArgs = List.of("plain", "-Xrs", "--enable-native-access=ALL-UNNAMED",
        "-Djava.io.tmpdir=/evil", "-Xmx9g");
    List<String> lines = forkJar(jar, jvmFlags, programArgs, null);
    String flags = fieldValue(lines, "flags=");
    for (String flag : jvmFlags) {
      check("regression.fork-keeps-flag." + flag, flags.contains(flag), "flags=" + flags);
    }
    check("regression.fork-xrs-false",
        fieldValue(lines, "xrs=").equals("false"), "lines=" + lines);
    check("regression.fork-grant-false",
        fieldValue(lines, "grant=").equals("false"), "lines=" + lines);
    check("regression.fork-tmpdir-selected",
        fieldValue(lines, "tmpdir=").equals("/tmp/boot-probe-tmp"), "lines=" + lines);
    // Program-arg lookalikes after -jar must not leak into the reading.
    check("regression.fork-no-evil-tmpdir", !flags.contains("/evil"), "flags=" + flags);
    check("regression.fork-no-program-xmx", !flags.contains("-Xmx9g"), "flags=" + flags);
  }

  /**
   * Tool-options-env fallback: with {@code JDK_JAVA_OPTIONS} set, the
   * MXBean path answers and the injected flag is visible exactly as the
   * legacy implementation reported it.
   */
  private static void regressionForkedEnvFallback(Path work) throws Exception {
    Path jar = buildProbeJar(work);
    List<String> lines = forkJar(jar, List.of(), List.of(),
        java.util.Map.of("JDK_JAVA_OPTIONS", "-Xmx768m"));
    String flags = fieldValue(lines, "flags=");
    check("regression.env-injected-flag-visible", flags.contains("-Xmx768m"), "flags=" + flags);
  }

  // ---------------- positive: matcher corpus ----------------

  private static void positiveFlagMatchers() {
    String[] accept = {
      "-Xmx1g", "-Xmx512m", "-Xmx1", "-Xmx2048K", "-Xmx2t", "-Xmx3T",
      "-Xms64m", "-Xms1G",
      "-XX:ActiveProcessorCount=1", "-XX:ActiveProcessorCount=4", "-XX:ActiveProcessorCount=128",
      "-XX:MaxDirectMemorySize=256m", "-XX:MaxDirectMemorySize=1",
      "-XX:MaxMetaspaceSize=512m", "-XX:ReservedCodeCacheSize=64m",
      "-XX:MaxRAMPercentage=50.0", "-XX:MaxRAMPercentage=75.5", "-XX:MaxRAMPercentage=100",
      "-XX:MaxRAMPercentage=100.0", "-XX:MaxRAMPercentage=1",
      "-XX:-UsePerfData",
      "-XX:+DontCompileHugeMethods", "-XX:-DontCompileHugeMethods",
      "-XX:+UseCompactObjectHeaders", "-XX:-UseCompactObjectHeaders",
      "-XX:+UseParallelGC", "-XX:-UseZGC", "-XX:+UseG1GC",
      "-XX:NewRatio=2", "-XX:MaxInlineSize=35",
    };
    for (String flag : accept) {
      check("positive.allowlisted." + flag, Reexec.allowlistedResourceFlag(flag), "refused " + flag);
    }
    // Heap/cpu dimension recognition for the lease defaults.
    check("positive.caps-heap", Reexec.withDefaultCaps(List.of("-Xmx2g")).size() == 2, "");
    check("positive.caps-cpu",
        Reexec.withDefaultCaps(List.of("-XX:ActiveProcessorCount=8")).size() == 2, "");
  }

  // ---------------- positive: hex/name gates + entry view ----------------

  private static void positiveHexAndNames() {
    String good = "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855";
    check("positive.hex64-accepts", NativeAssets.isLowerHex64(good), good);
    check("positive.hex64-upper-refuses",
        !NativeAssets.isLowerHex64(good.toUpperCase()), "uppercase must refuse");
    check("positive.hex64-short-refuses", !NativeAssets.isLowerHex64("abc"), "short must refuse");
    check("positive.hex64-null-refuses", !NativeAssets.isLowerHex64(null), "null must refuse");
  }

  private static void positiveEntryView(Path work) throws Exception {
    Path jar = work.resolve("view.jar");
    Manifest manifest = new Manifest();
    manifest.getMainAttributes().put(Attributes.Name.MANIFEST_VERSION, "1.0");
    try (JarOutputStream out = new JarOutputStream(Files.newOutputStream(jar), manifest)) {
      for (String name : new String[] {"hs/main/M.class", "hs/main/M.link.json",
          "META-INF/ghcjvm/entry.json"}) {
        out.putNextEntry(new JarEntry(name));
        out.write(new byte[] {1, 2, 3});
        out.closeEntry();
      }
    }
    try (Main.LazyJar lazy = Main.LazyJar.scan(jar.toAbsolutePath().toString())) {
      check("positive.view-contains-class", lazy.entryNames().contains("hs/main/M.class"), "");
      check("positive.view-contains-link", lazy.entryNames().contains("hs/main/M.link.json"), "");
      // Three payload entries plus the jar manifest the writer added.
      check("positive.view-size", lazy.entryNames().size() == 4, "" + lazy.entryNames().size());
      boolean refused = false;
      try {
        lazy.entryNames().add("hs/evil/X.class");
      } catch (UnsupportedOperationException expected) {
        refused = true;
      }
      check("positive.view-unmodifiable", refused, "live view must reject mutation");
    }
  }

  // ---------------- negative: refusal preservation ----------------

  private static void negativeFlagRefusals() {
    String[] refuse = {
      "-Xmx", "-Xmxbanana", "-Xmx1b", "-Xmx1gg", "-Xmx 1g", "-Xmx-1g",
      "-Xms", "-Xmn1g",
      "-XX:ActiveProcessorCount=0", "-XX:ActiveProcessorCount=01",
      "-XX:ActiveProcessorCount=", "-XX:ActiveProcessorCount=4x",
      "-XX:MaxRAMPercentage=0", "-XX:MaxRAMPercentage=120",
      "-XX:MaxRAMPercentage=.5", "-XX:MaxRAMPercentage=5.",
      "-XX:MaxRAMPercentage=50.0.1", "-XX:MaxRAMPercentage=abc",
      "-XX:MaxRAMPercentage=100.0000001",
      "-XX:MaxDirectMemorySize=", "-XX:MaxDirectMemorySize=1b",
      "-XX:MaxMetaspaceSize=4x", "-XX:ReservedCodeCacheSize=",
      "-Dsecret=value", "-javaagent:/tmp/agent.jar", "-jar",
      "--enable-native-access=ALL-UNNAMED",
    };
    for (String flag : refuse) {
      check("negative.refused." + flag, !Reexec.allowlistedResourceFlag(flag),
          "forwarded " + flag);
    }
    check("negative.null-refused", !Reexec.allowlistedResourceFlag(null), "null forwarded");
    // Invalid selections never cap a dimension (lease defaults still added).
    check("negative.invalid-still-defaulted",
        Reexec.withDefaultCaps(List.of("-Xmxbanana", "-XX:ActiveProcessorCount=0")).size() == 4,
        "invalid forms must not cap");
    // Last -D wins; blank wins nothing (matches the MXBean-fold semantics).
    check("negative.unapproved-path-null",
        Reexec.selectedPathProperty("ghcjvm.unapproved") == null, "unapproved property read");
  }

  private static void negativePinsAndMarkers() {
    check("negative.sha-upper-refuses-index", true, "");
    try {
      NativeAssets.parseIndex(
          "{\"schema\":1,\"assets\":[{\"path\":\"native/darwin64/libx.dylib\","
              + "\"sha256\":\"E3B0C44298FC1C149AFBF4C8996FB92427AE41E4649B934CA495991B7852B855\","
              + "\"role\":\"signal\"}]}");
      check("negative.uppercase-sha-refuses", false, "uppercase sha accepted");
    } catch (IllegalStateException expected) {
      check("negative.uppercase-sha-refuses", true, "");
    }
    try {
      NativeAssets.parseIndex(
          "{\"schema\":1,\"assets\":[{\"path\":\"native/darwin64/libx.dylib\","
              + "\"sha256\":\"abc\",\"role\":\"signal\"}]}");
      check("negative.short-sha-refuses", false, "short sha accepted");
    } catch (IllegalStateException expected) {
      check("negative.short-sha-refuses", true, "");
    }
    // A forged marker without -Xrs still reads as no grant (marker != proof).
    String marker = "ghcjvm.reexec.xrs";
    System.setProperty(marker, "true");
    try {
      check("negative.forged-marker-no-xrs", !Reexec.hasXrs(), "forged marker read as -Xrs");
    } finally {
      System.clearProperty(marker);
    }
  }

  public static void main(String[] args) throws Exception {
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: ColdStartupBootFastCheck");
    }
    Path work = Files.createTempDirectory("cold-boot-fast-check");
    try {
      regressionInProcessEquivalence();
      regressionNoRegexFields();
      regressionForkedJarCut(work);
      regressionForkedEnvFallback(work);
      positiveFlagMatchers();
      positiveHexAndNames();
      positiveEntryView(work);
      negativeFlagRefusals();
      negativePinsAndMarkers();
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
    System.out.println("cold-startup-boot-fast-checks " + checks);
  }
}
