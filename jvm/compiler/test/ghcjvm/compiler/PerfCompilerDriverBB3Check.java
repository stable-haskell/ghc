// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.driver.PureThPhaseHook;
import ghcjvm.compiler.driver.Resources;
import ghcjvm.compiler.driver.Subprocess;
import ghcjvm.compiler.driver.Supervisor;
import java.io.IOException;
import java.io.RandomAccessFile;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Duration;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.concurrent.TimeUnit;
import java.util.stream.Stream;

/**
 * B-B3 compiler-driver single-pass check
 * ({@code perf-compiler-driver-b-b3}).
 *
 * <p>Pins the Publish/PureTh/Resources/Subprocess/Supervisor/Validation/
 * ValidatorCli single-pass optimization slice with zero behavior change:
 * CLI exit codes, JSON schemas, and validation refusals are
 * bit-identical. Every leg prints {@code ok b-b3-...}; the last line is
 * {@code ok perf-compiler-driver-b-b3-triad (44 checks)}.
 *
 * <p>Run: {@code java -Xverify:all -cp .build/jvm/compiler:
 * .build/jvm/compiler-test:.build/jvm/rts:.build/jvm/rts-test
 * ghcjvm.compiler.PerfCompilerDriverBB3Check} (no validator classes on
 * this classpath by design: every leg runs without loading
 * {@code ghcjvm.validator}; ValidatorCli legs spawn a child JVM whose
 * classpath adds the built validator output).
 */
final class PerfCompilerDriverBB3Check {
  private PerfCompilerDriverBB3Check() {}

  private static int checks;

  private static void check(String name, boolean ok, String detail) {
    if (!ok) {
      throw new AssertionError("FAILED " + name + ": " + detail);
    }
    checks++;
    System.out.println("ok " + name);
  }

  public static void main(String[] argv) throws Exception {
    Path scratch = Files.createTempDirectory("perf-compiler-driver-b-b3-");
    try {
      regressionSeams();
      positiveSupervisor();
      positivePureTh();
      positiveResources(scratch);
      positiveSubprocess(scratch);
      positiveValidatorCli();
      negativePureTh();
      negativeResources(scratch);
      negativeSupervisor();
      negativeValidatorCli(scratch);
      System.out.println("ok perf-compiler-driver-b-b3-triad (" + checks + " checks)");
    } finally {
      deleteTree(scratch);
    }
  }

  // -- regression: the B-B3 seams exist only with the slice -----------

  private static void regressionSeams() throws Exception {
    Path dir = repoRoot().resolve("jvm/compiler/src/ghcjvm/compiler/driver");
    seam(dir, "Publish.java", "B-B3 single-pass delete",
        "b-b3-reg-publish-single-pass");
    String publish = Files.readString(dir.resolve("Publish.java"), StandardCharsets.UTF_8);
    check("b-b3-reg-publish-no-copy", !publish.contains(".toList());"),
        "Publish still materializes the walk");
    seam(dir, "Resources.java", "B-B3 shared hex codec",
        "b-b3-reg-resources-shared-hex");
    String resources = Files.readString(dir.resolve("Resources.java"), StandardCharsets.UTF_8);
    check("b-b3-reg-resources-one-codec",
        countOccurrences(resources, "HexFormat.of()") == 1,
        "expected exactly the shared HexFormat.of()");
    seam(dir, "Subprocess.java", "B-B3 single-pass sanitize",
        "b-b3-reg-subprocess-single-pass");
    String subprocess = Files.readString(dir.resolve("Subprocess.java"), StandardCharsets.UTF_8);
    check("b-b3-reg-subprocess-one-deny",
        subprocess.contains("DENY_ANY.matcher(name).find()"),
        "combined deny matcher missing");
    check("b-b3-reg-subprocess-no-scan",
        subprocess.contains("return DENY_ANY.matcher(name).find();")
            && !subprocess.contains("KEEP.contains(")
            && !subprocess.contains("pattern.matcher(name).find()"),
        "linear keep/deny scans remain");
    seam(dir, "Supervisor.java", "6 + toolArgv.size()",
        "b-b3-reg-supervisor-presized");
    seam(dir, "Validation.java", "the old `ordered` list existed only",
        "b-b3-reg-validation-no-ordered");
    String validation = Files.readString(dir.resolve("Validation.java"), StandardCharsets.UTF_8);
    check("b-b3-reg-validation-no-ordered-list",
        !validation.contains("List<Path> ordered"),
        "ordered accumulation remains");
    seam(dir, "ValidatorCli.java", "B-B3 single-pass escaper",
        "b-b3-reg-validatorcli-single-pass");
    String cli = Files.readString(dir.resolve("ValidatorCli.java"), StandardCharsets.UTF_8);
    check("b-b3-reg-validatorcli-no-replace",
        !cli.contains(".replace("),
        "chained replace passes remain");
    seam(dir, "PureThPhaseHook.java", "B-B3 single-pass closer scan",
        "b-b3-reg-pureth-single-pass");
    String hook = Files.readString(dir.resolve("PureThPhaseHook.java"), StandardCharsets.UTF_8);
    check("b-b3-reg-pureth-one-typed-scan",
        hook.contains("B-B3 single pass: one scan counts both typed shapes"),
        "fused hasNestedTyped scan missing");
    check("b-b3-reg-pureth-no-quadratic",
        !hook.contains(".substring(j + 1).contains(")
            && !hook.contains(".substring(k + 1).contains(")
            && !hook.contains(".substring(i + 3).contains(")
            && !hook.contains("countToken(\"[||\""),
        "quadratic closer scans remain");
    seam(dir, "PureThQuoteMask.java", "B-B3 single-pass binder keywords",
        "b-b3-reg-quotemask-in-place");
    String mask = Files.readString(dir.resolve("PureThQuoteMask.java"), StandardCharsets.UTF_8);
    check("b-b3-reg-quotemask-no-gateword",
        mask.contains("wordEqualsAt") && !mask.contains("gateWordAt"),
        "in-place word compare missing");
  }

  private static void seam(Path dir, String file, String marker, String leg) throws Exception {
    String text = Files.readString(dir.resolve(file), StandardCharsets.UTF_8);
    check(leg, text.contains(marker), "seam missing: " + marker + " in " + file);
  }

  private static int countOccurrences(String text, String token) {
    int count = 0;
    int from = 0;
    while (true) {
      int at = text.indexOf(token, from);
      if (at < 0) {
        return count;
      }
      count++;
      from = at + token.length();
    }
  }

  // -- positive: acceptance behavior is unchanged ----------------------

  private static void positiveSupervisor() {
    List<String> argv = Supervisor.argv(
        Path.of("/sup"), Duration.ofMillis(1500), 3, List.of("/tool", "a b", "--x"));
    check("b-b3-pos-supervisor-argv",
        argv.equals(List.of("/sup", "--timeout-ms", "1500",
            "--cpu-seconds", "3", "--", "/tool", "a b", "--x")),
        "argv mismatch: " + argv);
  }

  private static void positivePureTh() {
    check("b-b3-pos-pure-pure-source",
        PureThPhaseHook.findImpurity("module M where\nfoo = $(bar)\n").isEmpty(),
        "pure splice refused");
    check("b-b3-pos-pure-quote-masks-banned",
        PureThPhaseHook.findImpurity(
            "module M where\nfoo = $(bar)\n[d| baz sizeOf x |]\n").isEmpty(),
        "quotation payload leaked into the banned scan");
    check("b-b3-pos-pure-pat-splice",
        PureThPhaseHook.hasPatSplice("[p| x |]")
            && !PureThPhaseHook.hasPatSplice("[p| x")
            && !PureThPhaseHook.hasPatSplice("plain"),
        "pattern-splice query changed");
    check("b-b3-pos-pure-evaluate-pure-empty",
        PureThPhaseHook.evaluateSource("M", "module M where\nfoo = $(bar)\n").isEmpty(),
        "pure module refused");
  }

  private static void positiveResources(Path scratch) throws Exception {
    Path home = scratch.resolve("home").toAbsolutePath();
    Files.createDirectories(home);
    Resources.BootDoc doc = new Resources.BootDoc(home.resolve("x"),
        "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855");
    Resources resources = new Resources(home, home.resolve("fe"), home.resolve("java"),
        home.resolve("c.jar"), home.resolve("r.jar"), home.resolve("b.jar"),
        home.resolve("rts"), home.resolve("nat"), home.resolve("lic"),
        home.resolve("s.json"), List.of("/tmp"), home.resolve("idx"),
        List.of(doc), Map.of("k", "v"));
    check("b-b3-pos-resources-construct",
        resources.installHome().equals(home)
            && resources.bootDocs().size() == 1
            && resources.bootDocs().get(0).sha256().equals(doc.sha256()),
        "resource bindings changed");
  }

  private static void positiveSubprocess(Path scratch) throws Exception {
    String javaBin = System.getProperty("java.home") + "/bin/java";
    Subprocess.Outcome outcome = Subprocess.run(
        List.of(javaBin, "-version"), scratch, Duration.ofSeconds(60), Map.of());
    check("b-b3-pos-subprocess-run",
        outcome.exit() == 0 && !outcome.overCap() && !outcome.timedOut()
            && (outcome.stdout() + outcome.stderr()).contains("version"),
        "bounded run changed: exit=" + outcome.exit());
  }

  private static void positiveValidatorCli() throws Exception {
    Child help = runValidatorCli(List.of("--help"));
    check("b-b3-pos-cli-help",
        help.exit() == 0 && help.output().contains("usage: ValidatorCli"),
        "help changed: exit=" + help.exit());
    Child version = runValidatorCli(List.of("--version"));
    check("b-b3-pos-cli-version",
        version.exit() == 0
            && version.output().contains("ghcjvm-validator-cli 1.0.0")
            && version.output().contains("contract schema=jstg-v2.schema.json@"),
        "version changed: " + oneLine(version.output()));
    Path doc = repoRoot()
        .resolve("jvm/compiler/test/ghcjvm/compiler/fixtures/stable/StableFreeOk.jstg.json")
        .toAbsolutePath();
    Child valid = runValidatorCli(List.of("--deadline-ms", "60000", doc.toString()));
    String validLine = "VALID\t" + doc;
    check("b-b3-pos-cli-valid-doc",
        valid.exit() == 0
            && valid.output().lines().anyMatch(line -> line.equals(validLine)),
        "valid doc refused: " + oneLine(valid.output()));
  }

  // -- negative: refusals are bit-identical ----------------------------

  private static void negativePureTh() {
    Optional<PureThPhaseHook.ImpurityHit> runio = PureThPhaseHook.findImpurity(
        "module M where\nfoo = $(runIO bar)\n");
    check("b-b3-neg-pure-runio-refused",
        runio.isPresent()
            && runio.get().category().equals("CatRunIO")
            && runio.get().symbol().equals("runIO"),
        "runIO verdict changed: " + runio);
    Optional<PureThPhaseHook.ImpurityHit> unclosed = PureThPhaseHook.findImpurity(
        "module M where\nfoo = [e| bar\n");
    check("b-b3-neg-pure-unclosed-refused",
        unclosed.isPresent()
            && unclosed.get().category().equals("CatRunIO")
            && unclosed.get().symbol().equals("unclosed quasiquoter"),
        "unclosed verdict changed: " + unclosed);
    Optional<PureThPhaseHook.ImpurityHit> quoter = PureThPhaseHook.findImpurity(
        "module M where\nfoo = [sqlx| hello |]\n");
    check("b-b3-neg-pure-unknown-quoter",
        quoter.isPresent()
            && quoter.get().category().equals("CatRunIO")
            && quoter.get().symbol().equals("quasiquoter sqlx"),
        "quoter verdict changed: " + quoter);
    Optional<ghcjvm.compiler.driver.DriverPhaseHooks.HookRefusal> refusal =
        PureThPhaseHook.evaluateSource("M", "module M where\nfoo = $(runIO bar)\n");
    check("b-b3-neg-pure-evaluate-refusal-text",
        refusal.isPresent()
            && refusal.get().reason().equals(
                "pureth: module M refused [CatRunIO] runIO -- "
                    + "runIO executes arbitrary IO at compile time; "
                    + "express the splice as a pure expression (no iserv)"),
        "refusal text changed: " + refusal);
  }

  private static void negativeResources(Path scratch) {
    try {
      Path home = scratch.resolve("home").toAbsolutePath();
      Resources.BootDoc doc = new Resources.BootDoc(home.resolve("x"),
          "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855");
      new Resources(Path.of("rel"), home.resolve("fe"), home.resolve("java"),
          home.resolve("c.jar"), home.resolve("r.jar"), home.resolve("b.jar"),
          home.resolve("rts"), home.resolve("nat"), home.resolve("lic"),
          home.resolve("s.json"), List.of("/tmp"), home.resolve("idx"),
          List.of(doc), Map.of());
      check("b-b3-neg-resources-relative", false, "relative binding admitted");
    } catch (IllegalArgumentException e) {
      check("b-b3-neg-resources-relative",
          e.getMessage().contains("resource binding must be absolute"),
          "relative refusal changed: " + e.getMessage());
    }
    try {
      Path home = scratch.resolve("home").toAbsolutePath();
      new Resources(home, home.resolve("fe"), home.resolve("java"),
          home.resolve("c.jar"), home.resolve("r.jar"), home.resolve("b.jar"),
          home.resolve("rts"), home.resolve("nat"), home.resolve("lic"),
          home.resolve("s.json"), List.of("/tmp"), home.resolve("idx"),
          List.of(), Map.of());
      check("b-b3-neg-resources-empty-bootdocs", false, "empty bootDocs admitted");
    } catch (IllegalArgumentException e) {
      check("b-b3-neg-resources-empty-bootdocs",
          e.getMessage().contains("bootDocs must not be empty"),
          "empty refusal changed: " + e.getMessage());
    }
  }

  private static void negativeSupervisor() {
    expectIllegal("b-b3-neg-supervisor-empty-tool",
        () -> Supervisor.argv(Path.of("/sup"), Duration.ofMillis(1), 1, List.of()),
        "toolArgv must not be empty");
    expectIllegal("b-b3-neg-supervisor-relative-tool",
        () -> Supervisor.argv(Path.of("/sup"), Duration.ofMillis(1), 1,
            List.of("rel/tool")),
        "tool must be absolute");
    expectIllegal("b-b3-neg-supervisor-bad-timeout",
        () -> Supervisor.argv(Path.of("/sup"), Duration.ZERO, 1, List.of("/tool")),
        "timeout must be positive");
    expectIllegal("b-b3-neg-supervisor-bad-cpu",
        () -> Supervisor.argv(Path.of("/sup"), Duration.ofMillis(1), 0, List.of("/tool")),
        "cpuSeconds must be positive");
  }

  private interface ThrowingRunnable {
    void run();
  }

  private static void expectIllegal(String leg, ThrowingRunnable body, String fragment) {
    try {
      body.run();
    } catch (IllegalArgumentException e) {
      check(leg, e.getMessage() != null && e.getMessage().contains(fragment),
          "refusal changed: " + e.getMessage());
      return;
    }
    check(leg, false, "no refusal raised");
  }

  private static void negativeValidatorCli(Path scratch) throws Exception {
    Child usage = runValidatorCli(List.of());
    check("b-b3-neg-cli-usage",
        usage.exit() == 2 && usage.output().contains("usage: ValidatorCli"),
        "usage changed: exit=" + usage.exit());
    Child unknown = runValidatorCli(List.of("--bogus"));
    check("b-b3-neg-cli-unknown-option",
        unknown.exit() == 2 && unknown.output().contains("unknown option: --bogus"),
        "unknown-option changed: " + oneLine(unknown.output()));
    Child nonabsolute = runValidatorCli(List.of("--deadline-ms", "60000", "rel-doc"));
    check("b-b3-neg-cli-nonabsolute",
        nonabsolute.exit() == 1
            && nonabsolute.output().contains(
                "REFUSED\trel-doc\tCLI-ARGS\t#\t"
                    + "non-absolute doc path refused; absolute paths only: rel-doc"),
        "non-absolute refusal changed: " + oneLine(nonabsolute.output()));
    Path missing = scratch.resolve("missing-doc.json").toAbsolutePath();
    Child gone = runValidatorCli(List.of("--deadline-ms", "60000", missing.toString()));
    check("b-b3-neg-cli-missing",
        gone.exit() == 1
            && gone.output().contains("REFUSED\t" + missing + "\tCLI-IO\t#\tcannot read "),
        "missing refusal changed: " + oneLine(gone.output()));
    Path huge = scratch.resolve("huge-doc.json").toAbsolutePath();
    try (RandomAccessFile sparse = new RandomAccessFile(huge.toFile(), "rw")) {
      sparse.setLength(64L * 1024L * 1024L + 1L);
    }
    Child limit = runValidatorCli(List.of("--deadline-ms", "60000", huge.toString()));
    check("b-b3-neg-cli-limit",
        limit.exit() == 1
            && limit.output().contains("REFUSED\t" + huge + "\tLIMIT\t#\t"
                + "document exceeds the 67108864-byte read bound; refusing"),
        "limit refusal changed: " + oneLine(limit.output()));
    Path garbage = scratch.resolve("garbage-doc.json").toAbsolutePath();
    Files.writeString(garbage, "this is not json", StandardCharsets.UTF_8);
    Child invalid = runValidatorCli(List.of("--deadline-ms", "60000", garbage.toString()));
    check("b-b3-neg-cli-invalid-doc",
        invalid.exit() == 1
            && invalid.output().contains("REFUSED\t" + garbage + "\tV1.3\t#\t"),
        "invalid refusal changed: " + oneLine(invalid.output()));
    Child tab = runValidatorCli(List.of("--deadline-ms", "60000", "rel\twith\\tab"));
    String tabLine = "REFUSED\trel\\twith\\\\tab\tCLI-ARGS\t#\t"
        + "non-absolute doc path refused; absolute paths only: rel\\twith\\\\tab";
    check("b-b3-neg-cli-escape-tab",
        tab.exit() == 1 && tab.output().contains(tabLine),
        "tab/backslash escape changed: " + oneLine(tab.output()));
  }

  // -- helpers ----------------------------------------------------------

  /** One spawned ValidatorCli run with combined output. */
  private record Child(int exit, String output) {}

  private static Child runValidatorCli(List<String> args) throws Exception {
    Path root = repoRoot();
    String cp = String.join(java.io.File.pathSeparator,
        root.resolve(".build/jvm/compiler").toString(),
        root.resolve(".build/jvm/compiler-test").toString(),
        root.resolve(".build/jvm/rts").toString(),
        root.resolve(".build/jvm/rts-test").toString(),
        root.resolve(".build/jvm/validator").toString());
    List<String> command = new ArrayList<>();
    command.add(System.getProperty("java.home") + "/bin/java");
    command.add("-cp");
    command.add(cp);
    command.add("ghcjvm.compiler.driver.ValidatorCli");
    command.addAll(args);
    ProcessBuilder builder = new ProcessBuilder(command);
    builder.directory(root.toFile());
    builder.redirectErrorStream(true);
    Process process = builder.start();
    StringBuilder out = new StringBuilder();
    try (java.io.InputStream in = process.getInputStream()) {
      byte[] chunk = new byte[8192];
      int read;
      while ((read = in.read(chunk)) != -1) {
        out.append(new String(chunk, 0, read, StandardCharsets.UTF_8));
      }
    }
    boolean finished = process.waitFor(120, TimeUnit.SECONDS);
    if (!finished) {
      process.destroyForcibly();
      throw new IOException("ValidatorCli hung: " + args);
    }
    return new Child(process.exitValue(), out.toString());
  }

  /** Repo root resolved upward from the working directory. */
  private static Path repoRoot() {
    Path dir = Path.of("").toAbsolutePath();
    for (int i = 0; i < 8 && dir != null; i++) {
      if (Files.isRegularFile(
          dir.resolve("jvm/compiler/src/ghcjvm/compiler/driver/Resources.java"))) {
        return dir;
      }
      dir = dir.getParent();
    }
    throw new IllegalStateException(
        "cannot locate repo root from " + Path.of("").toAbsolutePath());
  }

  private static void deleteTree(Path root) throws IOException {
    if (root == null || !Files.exists(root)) {
      return;
    }
    try (Stream<Path> walk = Files.walk(root)) {
      walk.sorted(Comparator.reverseOrder()).forEach(path -> {
        try {
          Files.deleteIfExists(path);
        } catch (IOException ignored) {
          // Best effort in the harness: the legs already recorded verdicts.
        }
      });
    }
  }

  private static String oneLine(String text) {
    if (text == null || text.isEmpty()) {
      return "(no message)";
    }
    String line = text.contains("\n") ? text.substring(0, text.indexOf('\n')) : text;
    return line.length() <= 300 ? line : line.substring(0, 300);
  }
}
