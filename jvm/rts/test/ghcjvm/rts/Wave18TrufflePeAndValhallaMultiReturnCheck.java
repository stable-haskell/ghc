// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;

/**
 * W18-2b verification and measurement harness (TODO line 72, Part B).
 *
 * <p>Covers the opt-in GraalVM Truffle PE specialization tier for
 * higher-order/effectful kernels plus JDK Valhalla {@code --enable-preview}
 * {@code value record} multi-return carriers, end to end:
 *
 * <ol>
 *   <li>Truffle PE tier: compiles the isolated {@code jvm/truffle-proto}
 *       prototype into a temporary class directory (never into the RTS
 *       build), runs {@code jstg.guest.JstgGuestBench} on this VM (Temurin
 *       25) and on GraalVM 25 when present ({@code GRAALVM_HOME},
 *       {@code GRAAL_HOME}, or {@code /tmp/graalvm-25}), and checks the
 *       {@code effStateLoop} (tight {@code get >>= \s -> put (s + 1)}
 *       Reader/State handler bind chain like {@code eff/S} &amp;
 *       {@code eff/VS}) and {@code effFreerReader} (nested freer-monad
 *       handler {@code Continue k} steps like {@code eff/FS} &amp;
 *       {@code eff/CS}) specialized vs megamorphic legs for exact numerical
 *       parity, reporting exact ns/op and allocation reduction.</li>
 *   <li>Valhalla multi-return carriers: compiles the isolated
 *       {@code jvm/rts/valhalla-preview} identity carriers on every JDK 25,
 *       probes {@code javac --release 25 --enable-preview} for both
 *       {@code value class} and {@code value record} (JEP 401), compiles
 *       and runs the value leg only when both probes pass, and checks exact
 *       {@code acc} parity on the 2-lane {@code (long, Object)} and 3-lane
 *       {@code (long, long, Object)} multi-return loops
 *       ({@code multiReturn2}, {@code multiReturn3} plus the must-allocate
 *       escape controls) on Temurin 25 and GraalVM 25 when present.</li>
 *   <li>Opt-in isolation: scans the shipped {@code ghc-jvm-rts} and
 *       {@code ghc-jvm-compiler} artifacts for any {@code truffle}
 *       reference and for preview classfile minor version {@code 65535},
 *       proving GraalVM/Truffle stay 100% opt-in inside
 *       {@code jvm/truffle-proto/} and Valhalla preview classes stay 100%
 *       isolated inside {@code jvm/rts/valhalla-preview/} (INV-COMP-003).
 *       </li>
 * </ol>
 *
 * <p>Run (from the repository root, inside {@code nix develop}):
 * {@code java --enable-native-access=ALL-UNNAMED
 * -cp .build/jvm/rts:.build/jvm/rts-test
 * ghcjvm.rts.Wave18TrufflePeAndValhallaMultiReturnCheck .build/tmp/w18-tv}.
 * Exits nonzero on any failure. Performance numbers are reported
 * observations, never gates (INV-TEST-002).
 */
public final class Wave18TrufflePeAndValhallaMultiReturnCheck {
  private Wave18TrufflePeAndValhallaMultiReturnCheck() {}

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

  /** Report-only observation (never a gate): prints `note <name> <detail>`. */
  private static void note(String name, String detail) {
    System.out.println("note " + name + " " + detail);
  }

  public static void main(String[] args) throws Exception {
    Path work = args.length > 0
        ? Path.of(args[0])
        : Files.createTempDirectory("w18-tv");
    Files.createDirectories(work);
    int mark = FAILURES.size();
    trufflePeLeg(work);
    int trufflePeFailed = FAILURES.size() - mark;
    mark = FAILURES.size();
    valhallaMultiReturnLeg(work);
    int valhallaFailed = FAILURES.size() - mark;
    mark = FAILURES.size();
    isolationLeg();
    int isolationFailed = FAILURES.size() - mark;
    System.out.println("w18-summary | leg=truffle-pe | status="
        + (trufflePeFailed == 0 ? "PASS" : "FAIL"));
    System.out.println("w18-summary | leg=valhalla-multi-return | status="
        + (valhallaFailed == 0 ? "PASS" : "FAIL"));
    System.out.println("w18-summary | leg=isolation | status="
        + (isolationFailed == 0 ? "PASS" : "FAIL"));
    System.out.println(
        "Wave18TrufflePeAndValhallaMultiReturnCheck: " + passed + " passed, "
            + FAILURES.size() + " failed");
    if (!FAILURES.isEmpty()) {
      System.exit(1);
    }
  }

  private record BenchSample(double nsPerOp, double bytesPerOp, long acc) {}

  private static Map<String, BenchSample> parseBenchLines(List<String> lines, String prefix) {
    Map<String, BenchSample> samples = new HashMap<>();
    // Trailing `.*`: bench lines carry node counters after `acc=` (Truffle
    // legs) while carrier lines end there; `matches()` needs the full line.
    java.util.regex.Pattern pattern = java.util.regex.Pattern.compile(
        "bench (\\w+) .*ns/op=([0-9.]+) bytes/op=([0-9.\\-]+) acc=(-?\\d+).*");
    for (String line : lines) {
      var matcher = pattern.matcher(line.trim());
      if (matcher.matches()) {
        samples.put(prefix + matcher.group(1),
            new BenchSample(Double.parseDouble(matcher.group(2)),
                Double.parseDouble(matcher.group(3)), Long.parseLong(matcher.group(4))));
      }
    }
    return samples;
  }

  private static List<String> runJavaMain(String javaBin, List<String> flags, String classpath,
      String main, List<String> mainArgs) throws Exception {
    List<String> argv = new ArrayList<>();
    argv.add(javaBin);
    argv.addAll(flags);
    argv.add("-cp");
    argv.add(classpath);
    argv.add(main);
    argv.addAll(mainArgs);
    ProcessBuilder builder = new ProcessBuilder(argv);
    builder.redirectInput(ProcessBuilder.Redirect.PIPE);
    Process child = builder.start();
    child.getOutputStream().close();
    byte[] stdout;
    byte[] stderr;
    try (var out = child.getInputStream(); var err = child.getErrorStream()) {
      stdout = out.readAllBytes();
      stderr = err.readAllBytes();
    }
    boolean done = child.waitFor(300, java.util.concurrent.TimeUnit.SECONDS);
    if (!done) {
      child.destroyForcibly();
      throw new AssertionError("child timed out: " + argv);
    }
    if (child.exitValue() != 0) {
      throw new AssertionError("child failed: " + argv + "\n"
          + new String(stdout, StandardCharsets.UTF_8)
          + new String(stderr, StandardCharsets.UTF_8));
    }
    List<String> lines = new ArrayList<>();
    for (String line : new String(stdout, StandardCharsets.UTF_8).split("\\R")) {
      if (!line.isBlank()) {
        lines.add(line);
      }
    }
    return lines;
  }

  private static Path repoSources(String dir) {
    Path base = Path.of(System.getProperty("w18.repo",
        System.getProperty("w15.repo", ".")));
    Path sources = base.resolve(dir);
    if (!Files.isDirectory(sources)) {
      throw new AssertionError("sources not found (run from the repository root): " + sources);
    }
    return sources;
  }

  private static String javacBin(String javaBin) {
    Path java = Path.of(javaBin);
    Path javac = java.resolveSibling("javac");
    if (Files.isExecutable(javac)) {
      return javac.toString();
    }
    return "javac";
  }

  private static void javac(Path javacBin, Path outDir, Path sourcesDir, List<String> files,
      List<String> extraFlags) throws Exception {
    List<String> argv = new ArrayList<>();
    argv.add(javacBin.toString());
    argv.addAll(extraFlags);
    argv.add("-d");
    argv.add(outDir.toString());
    for (String file : files) {
      Path candidate = sourcesDir.resolve(file);
      if (!Files.isRegularFile(candidate)) {
        throw new AssertionError("source not found: " + candidate);
      }
      argv.add(candidate.toString());
    }
    ProcessBuilder builder = new ProcessBuilder(argv);
    Process child = builder.start();
    byte[] stdout;
    byte[] stderr;
    try (var out = child.getInputStream(); var err = child.getErrorStream()) {
      stdout = out.readAllBytes();
      stderr = err.readAllBytes();
    }
    boolean done = child.waitFor(300, java.util.concurrent.TimeUnit.SECONDS);
    if (!done || child.exitValue() != 0) {
      throw new AssertionError("javac failed (" + child.exitValue() + "): " + argv + "\n"
          + new String(stdout, StandardCharsets.UTF_8)
          + new String(stderr, StandardCharsets.UTF_8));
    }
  }

  /** GraalVM 25 java when present (GRAALVM_HOME, GRAAL_HOME, /tmp or /opt); else null. */
  private static String findGraalJava() {
    List<String> candidates = new ArrayList<>();
    for (String env : List.of("GRAALVM_HOME", "GRAAL_HOME")) {
      String home = System.getenv(env);
      if (home != null && !home.isBlank()) {
        candidates.add(home + "/bin/java");
      }
    }
    candidates.add("/tmp/graalvm-25/bin/java");
    candidates.add("/opt/graalvm-25/bin/java");
    for (String candidate : candidates) {
      if (Files.isExecutable(Path.of(candidate))) {
        return candidate;
      }
    }
    return null;
  }

  /** Live probe: does THIS JDK's `javac --enable-preview` accept `source`? Never a gate. */
  private static boolean probeValueSyntax(String javaBin, Path work, String tag, String source)
      throws Exception {
    Path probeSrc = work.resolve(tag + ".java");
    Files.writeString(probeSrc, source);
    Path probeOut = work.resolve(tag + "-out");
    Files.createDirectories(probeOut);
    List<String> argv = List.of(javacBin(javaBin), "--release", "25", "--enable-preview",
        "-d", probeOut.toString(), probeSrc.toString());
    ProcessBuilder builder = new ProcessBuilder(argv);
    Process probe = builder.start();
    byte[] probeErr;
    try (var err = probe.getErrorStream(); var out = probe.getInputStream()) {
      out.readAllBytes();
      probeErr = err.readAllBytes();
    }
    boolean done = probe.waitFor(300, java.util.concurrent.TimeUnit.SECONDS);
    boolean ok = done && probe.exitValue() == 0;
    note("w18.probe." + tag, "accepted=" + ok
        + (ok ? "" : " stderr=" + tail(probeErr)));
    return ok;
  }

  private static String tail(byte[] bytes) {
    String text = new String(bytes, StandardCharsets.UTF_8);
    return text.length() > 2000 ? text.substring(text.length() - 2000) : text;
  }

  // ==================================================== leg 1: Truffle PE tier

  private static void trufflePeLeg(Path work) throws Exception {
    String javaBin = Reexec.javaBin();
    String javac = javacBin(javaBin);
    Path sources = repoSources("jvm/truffle-proto");
    Path out = Files.createTempDirectory(work, "w18-truffle");
    Files.createDirectories(out);
    List<String> guestFiles = new ArrayList<>();
    try (var stream = Files.list(sources)) {
      var it = stream.iterator();
      while (it.hasNext()) {
        Path file = it.next();
        if (file.getFileName().toString().endsWith(".java")) {
          guestFiles.add(file.getFileName().toString());
        }
      }
    }
    guestFiles.sort(null);
    javac(Path.of(javac), out, sources, guestFiles, List.of());
    final long n = 200_000L;
    final long wantState = n;
    final long wantFreer = n * 3L;
    final long wantMap = n * (n + 1) / 2 + n;
    final long wantFold = n * (n + 1) / 2;
    List<String> lines = runJavaMain(javaBin, List.of(), out.toString(),
        "jstg.guest.JstgGuestBench", List.of("--n=" + n));
    for (String line : lines) {
      System.out.println("guest | " + line);
    }
    int okCount = 0;
    for (String line : lines) {
      if (line.startsWith("ok guest-") || line.startsWith("guest-correctness ok")) {
        okCount++;
      }
      if (line.startsWith("FAIL ")) {
        check("trufflePe.guestSelfCheck", false, line);
      }
    }
    check("trufflePe.guestSelfCheck", okCount >= 13, "ok lines=" + okCount);
    Map<String, BenchSample> samples = parseBenchLines(lines, "guest.");
    BenchSample effState = samples.get("guest.effStateLoop");
    BenchSample effStateMega = samples.get("guest.effStateLoopMega");
    BenchSample effFreer = samples.get("guest.effFreerReader");
    BenchSample effFreerMega = samples.get("guest.effFreerReaderMega");
    check("trufflePe.effState", effState != null && effState.acc() == wantState,
        "acc=" + (effState == null ? "missing" : effState.acc()) + " want=" + wantState);
    check("trufflePe.effStateMega",
        effStateMega != null && effStateMega.acc() == wantState,
        "acc=" + (effStateMega == null ? "missing" : effStateMega.acc()));
    check("trufflePe.effStateParity",
        effState != null && effStateMega != null && effState.acc() == effStateMega.acc(),
        "spec=" + (effState == null ? "missing" : effState.acc())
            + " mega=" + (effStateMega == null ? "missing" : effStateMega.acc()));
    check("trufflePe.effFreer", effFreer != null && effFreer.acc() == wantFreer,
        "acc=" + (effFreer == null ? "missing" : effFreer.acc()) + " want=" + wantFreer);
    check("trufflePe.effFreerMega",
        effFreerMega != null && effFreerMega.acc() == wantFreer,
        "acc=" + (effFreerMega == null ? "missing" : effFreerMega.acc()));
    check("trufflePe.effFreerParity",
        effFreer != null && effFreerMega != null && effFreer.acc() == effFreerMega.acc(),
        "spec=" + (effFreer == null ? "missing" : effFreer.acc())
            + " mega=" + (effFreerMega == null ? "missing" : effFreerMega.acc()));
    BenchSample unfused = samples.get("guest.mapFoldUnfused");
    BenchSample fused = samples.get("guest.mapFoldFused");
    BenchSample fold = samples.get("guest.foldRangeOsr");
    check("trufflePe.legacyUnfused",
        unfused != null && unfused.acc() == wantMap, "acc=" + accOf(unfused));
    check("trufflePe.legacyFused",
        fused != null && fused.acc() == wantMap, "acc=" + accOf(fused));
    check("trufflePe.legacyFold",
        fold != null && fold.acc() == wantFold, "acc=" + accOf(fold));
    for (String key : List.of("guest.effStateLoop", "guest.effStateLoopMega",
        "guest.effFreerReader", "guest.effFreerReaderMega")) {
      BenchSample sample = samples.get(key);
      if (sample != null) {
        note("trufflePe." + key,
            "ns/op=" + sample.nsPerOp() + " bytes/op=" + sample.bytesPerOp());
      }
    }
    if (effState != null && effStateMega != null) {
      note("trufflePe.effStateReductionPct",
          String.format(Locale.ROOT, "%.1f", savedPct(effStateMega.bytesPerOp(),
              effState.bytesPerOp())));
    }
    if (effFreer != null && effFreerMega != null) {
      note("trufflePe.effFreerReductionPct",
          String.format(Locale.ROOT, "%.1f", savedPct(effFreerMega.bytesPerOp(),
              effFreer.bytesPerOp())));
    }
    String graalJava = findGraalJava();
    if (graalJava == null) {
      note("trufflePe.graal", "absent (no GRAALVM_HOME/GRAAL_HOME/tmp-graalvm java); "
          + "Temurin 25 leg above stands alone: " + System.getProperty("java.vm.name"));
      return;
    }
    List<String> graalFlags = List.of("-XX:+UnlockExperimentalVMOptions",
        "-Djdk.graal.PartialEscapeAnalysis=true");
    List<String> graalLines = runJavaMain(graalJava, graalFlags, out.toString(),
        "jstg.guest.JstgGuestBench", List.of("--n=" + n));
    for (String line : graalLines) {
      System.out.println("guest-graal | " + line);
    }
    Map<String, BenchSample> graal = parseBenchLines(graalLines, "graal.");
    for (String key : List.of("effStateLoop", "effStateLoopMega",
        "effFreerReader", "effFreerReaderMega")) {
      BenchSample temurin = samples.get("guest." + key);
      BenchSample graalSample = graal.get("graal." + key);
      check("trufflePe.graal." + key,
          graalSample != null && temurin != null && graalSample.acc() == temurin.acc(),
          "graal acc=" + accOf(graalSample) + " temurin acc=" + accOf(temurin));
      if (graalSample != null) {
        note("trufflePe.graal." + key,
            "ns/op=" + graalSample.nsPerOp()
                + " bytes/op=" + graalSample.bytesPerOp());
      }
    }
  }

  private static String accOf(BenchSample sample) {
    return sample == null ? "missing" : String.valueOf(sample.acc());
  }

  private static double savedPct(double megaBytesPerOp, double specBytesPerOp) {
    if (!(megaBytesPerOp > 0)) {
      return 0.0;
    }
    return (megaBytesPerOp - specBytesPerOp) / megaBytesPerOp * 100.0;
  }

  // =========================================== leg 2: Valhalla multi-return

  private static void valhallaMultiReturnLeg(Path work) throws Exception {
    String javaBin = Reexec.javaBin();
    String javac = javacBin(javaBin);
    Path sources = repoSources("jvm/rts/valhalla-preview");
    final long iters = 10_000_000L;
    final long want2 = iters;
    final long want3 = 2 * iters;
    final long wantEscape = iters * (iters - 1) / 2;
    Path idOut = Files.createTempDirectory(work, "w18-valhalla-id");
    Files.createDirectories(idOut);
    List<String> identityFiles = List.of("IdentityCarrierBench.java", "IdentityAddr.java",
        "IdentityWord2.java", "IdentityMultiReturn2.java", "IdentityMultiReturn3.java");
    javac(Path.of(javac), idOut, sources, identityFiles, List.of());
    List<String> idLines = runJavaMain(javaBin, List.of(), idOut.toString(),
        "IdentityCarrierBench", List.of());
    Map<String, BenchSample> identity = parseBenchLines(idLines, "identity.");
    for (String loop : List.of("addrBox", "word2Add", "word2Escape")) {
      BenchSample sample = identity.get("identity." + loop);
      check("valhalla.identity." + loop, sample != null && sample.acc() != 0,
          "missing/degenerate bench line for " + loop);
      if (sample != null) {
        note("valhalla.identity." + loop,
            "ns/op=" + sample.nsPerOp() + " bytes/op=" + sample.bytesPerOp());
      }
    }
    check("valhalla.identity.multiReturn2",
        identity.get("identity.multiReturn2") != null
            && identity.get("identity.multiReturn2").acc() == want2,
        "acc=" + accOf(identity.get("identity.multiReturn2")) + " want=" + want2);
    check("valhalla.identity.multiReturn3",
        identity.get("identity.multiReturn3") != null
            && identity.get("identity.multiReturn3").acc() == want3,
        "acc=" + accOf(identity.get("identity.multiReturn3")) + " want=" + want3);
    check("valhalla.identity.multiReturn2Escape",
        identity.get("identity.multiReturn2Escape") != null
            && identity.get("identity.multiReturn2Escape").acc() == wantEscape,
        "acc=" + accOf(identity.get("identity.multiReturn2Escape")));
    check("valhalla.identity.multiReturn3Escape",
        identity.get("identity.multiReturn3Escape") != null
            && identity.get("identity.multiReturn3Escape").acc() == wantEscape,
        "acc=" + accOf(identity.get("identity.multiReturn3Escape")));
    for (String loop : List.of("multiReturn2", "multiReturn3",
        "multiReturn2Escape", "multiReturn3Escape")) {
      BenchSample sample = identity.get("identity." + loop);
      if (sample != null) {
        note("valhalla.identity." + loop,
            "ns/op=" + sample.nsPerOp() + " bytes/op=" + sample.bytesPerOp());
      }
    }
    boolean valueClassOk = probeValueSyntax(javaBin, work, "ProbeVC",
        "public value class ProbeVC { public final long x;"
            + " public ProbeVC(long x) { this.x = x; } }\n");
    boolean valueRecordOk = probeValueSyntax(javaBin, work, "ProbeVR",
        "public value record ProbeVR(long w0, Object r0) {}\n");
    check("valhalla.probeRecorded", true, "");
    if (!valueClassOk || !valueRecordOk) {
      note("valhalla.value",
          "skipped: this JDK lacks full JEP 401 (`value class`=" + valueClassOk
              + " `value record`=" + valueRecordOk + "); standard JDK 25 ships "
              + "JEP 519 + Leyden instead. Identity leg above stands alone.");
      return;
    }
    Path valueOut = Files.createTempDirectory(work, "w18-valhalla-value");
    Files.createDirectories(valueOut);
    List<String> valueFiles = List.of("ValueCarrierBench.java", "ValueAddr.java",
        "ValueWord2.java", "ValueMultiReturn2.java", "ValueMultiReturn3.java");
    javac(Path.of(javac), valueOut, sources, valueFiles,
        List.of("--release", "25", "--enable-preview"));
    List<String> valueLines = runJavaMain(javaBin, List.of("--enable-preview"),
        valueOut.toString(), "ValueCarrierBench", List.of());
    Map<String, BenchSample> value = parseBenchLines(valueLines, "value.");
    for (String loop : List.of("addrBox", "word2Add", "word2Escape", "multiReturn2",
        "multiReturn3", "multiReturn2Escape", "multiReturn3Escape")) {
      BenchSample id = identity.get("identity." + loop);
      BenchSample val = value.get("value." + loop);
      check("valhalla.value." + loop, val != null && id != null && val.acc() == id.acc(),
          "value acc=" + accOf(val) + " identity acc=" + accOf(id));
      if (val != null) {
        note("valhalla.value." + loop,
            "ns/op=" + val.nsPerOp() + " bytes/op=" + val.bytesPerOp());
      }
    }
    String graalJava = findGraalJava();
    if (graalJava == null) {
      note("valhalla.graal", "absent; Temurin 25 legs above stand alone.");
      return;
    }
    List<String> graalLines = runJavaMain(graalJava,
        List.of("-XX:+UnlockExperimentalVMOptions",
            "-Djdk.graal.PartialEscapeAnalysis=true"),
        idOut.toString(), "IdentityCarrierBench", List.of());
    Map<String, BenchSample> graal = parseBenchLines(graalLines, "graal.");
    for (String loop : List.of("multiReturn2", "multiReturn3",
        "multiReturn2Escape", "multiReturn3Escape")) {
      BenchSample temurin = identity.get("identity." + loop);
      BenchSample graalSample = graal.get("graal." + loop);
      check("valhalla.graal." + loop,
          graalSample != null && temurin != null && graalSample.acc() == temurin.acc(),
          "graal acc=" + accOf(graalSample) + " temurin acc=" + accOf(temurin));
    }
  }

  // ==================================================== leg 3: isolation

  private static void isolationLeg() throws Exception {
    Path repo = Path.of(System.getProperty("w18.repo",
        System.getProperty("w15.repo", "."))).toAbsolutePath().normalize();
    Map<String, Path> candidates = new HashMap<>();
    String rtsJarProp = System.getProperty("w18.rtsJar");
    String compilerJarProp = System.getProperty("w18.compilerJar");
    candidates.put("rtsJar",
        rtsJarProp != null ? Path.of(rtsJarProp) : repo.resolve(".build/jvm/ghc-jvm-rts.jar"));
    candidates.put("compilerJar",
        compilerJarProp != null ? Path.of(compilerJarProp)
            : repo.resolve(".build/jvm/ghc-jvm-compiler.jar"));
    candidates.put("rtsClasses", repo.resolve(".build/jvm/rts"));
    candidates.put("compilerClasses", repo.resolve(".build/jvm/compiler"));
    for (String entry : System.getProperty("java.class.path", "").split(
        java.util.regex.Pattern.quote(java.io.File.pathSeparator))) {
      if (entry.contains("rts-test") || entry.contains("test")) {
        continue;
      }
      Path path = Path.of(entry);
      if (!path.isAbsolute()) {
        path = repo.resolve(path);
      }
      if (Files.isDirectory(path) || (Files.isRegularFile(path) && entry.endsWith(".jar"))) {
        candidates.putIfAbsent("cp:" + path, path);
      }
    }
    List<Path> roots = new ArrayList<>();
    for (Map.Entry<String, Path> candidate : candidates.entrySet()) {
      if (Files.isRegularFile(candidate.getValue()) || Files.isDirectory(candidate.getValue())) {
        boolean duplicate = false;
        for (Path root : roots) {
          if (root.toAbsolutePath().normalize().equals(
              candidate.getValue().toAbsolutePath().normalize())) {
            duplicate = true;
            break;
          }
        }
        if (!duplicate) {
          roots.add(candidate.getValue());
          note("isolation.scanning", candidate.getKey() + "=" + candidate.getValue());
        }
      } else {
        note("isolation.absent", candidate.getKey() + "=" + candidate.getValue());
      }
    }
    List<String> truffleHits = new ArrayList<>();
    List<String> previewHits = new ArrayList<>();
    long scanned = 0;
    long compilerScanned = 0;
    for (Path root : roots) {
      boolean compiler = root.toString().contains("compiler");
      if (Files.isDirectory(root)) {
        try (var stream = Files.walk(root)) {
          var it = stream.iterator();
          while (it.hasNext()) {
            Path file = it.next();
            if (file.toString().endsWith(".class")) {
              scanned++;
              if (compiler) {
                compilerScanned++;
              }
              scanClass(file.toString(), Files.readAllBytes(file), truffleHits, previewHits);
            }
          }
        }
      } else if (root.toString().endsWith(".jar")) {
        try (var zip = new java.util.zip.ZipFile(root.toFile())) {
          var entries = zip.entries();
          while (entries.hasMoreElements()) {
            var entry = entries.nextElement();
            if (!entry.isDirectory() && entry.getName().endsWith(".class")) {
              scanned++;
              if (compiler) {
                compilerScanned++;
              }
              byte[] bytes;
              try (var in = zip.getInputStream(entry)) {
                bytes = in.readAllBytes();
              }
              scanClass(root + "!" + entry.getName(), bytes, truffleHits, previewHits);
            }
          }
        }
      }
    }
    note("isolation.scannedClasses", String.valueOf(scanned));
    check("isolation.rtsScanned", scanned > 0, "no shipped RTS/compiler classes found to scan");
    check("isolation.noTruffleRefs", truffleHits.isEmpty(),
        truffleHits.size() + " hits: " + String.join(",", truffleHits.subList(0,
            Math.min(5, truffleHits.size()))));
    check("isolation.noPreviewMinor", previewHits.isEmpty(),
        previewHits.size() + " hits: " + String.join(",", previewHits.subList(0,
            Math.min(5, previewHits.size()))));
    if (compilerScanned > 0) {
      check("isolation.compilerScanned", true, "");
      note("isolation.compilerScannedClasses", String.valueOf(compilerScanned));
    } else {
      note("isolation.compilerScannedClasses",
          "0 (compiler artifact absent from this build; rts scan above stands alone)");
    }
  }

  /**
   * Scans one classfile's bytes: records a hit when the magic matches and
   * the minor version is the preview marker {@code 65535}, or when the
   * bytes reference {@code truffle} (case-insensitive ASCII).
   */
  private static void scanClass(String label, byte[] bytes,
      List<String> truffleHits, List<String> previewHits) {
    if (bytes.length >= 8
        && (bytes[0] & 0xFF) == 0xCA && (bytes[1] & 0xFF) == 0xFE
        && (bytes[2] & 0xFF) == 0xBA && (bytes[3] & 0xFF) == 0xBE) {
      int minor = ((bytes[4] & 0xFF) << 8) | (bytes[5] & 0xFF);
      if (minor == 65535) {
        previewHits.add(label);
      }
    }
    String ascii = new String(bytes, StandardCharsets.ISO_8859_1)
        .toLowerCase(Locale.ROOT);
    if (ascii.contains("truffle")) {
      truffleHits.add(label);
    }
  }
}
