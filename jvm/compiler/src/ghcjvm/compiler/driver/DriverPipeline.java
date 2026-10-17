// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.driver;

import ghcjvm.compiler.SourceDriver;
import java.io.File;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Duration;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.stream.Stream;

/**
 * Source-build orchestration behind the {@link SourceDriver} facade.
 *
 * <p>Stage order mirrors the reference executable op exactly:
 * install-tree resource discovery, Java 25 probe, frontend export
 * (from the request's invocation directory, absolute owned JSTG and
 * GHC output directories, {@code -i} source parent joined onto one
 * flag, the source by its original spelling), full validation of the
 * snapshotted boot-library documents plus the fresh export through
 * the installed {@code jstg2} lane, JSTG compilation with {@code
 * --require-entry} on the Bouncy Castle classpath, executable
 * assembly with the repo's own native-access flag, optional metadata
 * pruning on the assembled JAR only after full production
 * validation of the unchanged original, and atomic publish. The
 * driver alone publishes: stages write only under owned staging
 * directories and {@link Publish} hashes before the single atomic
 * rename onto the requested output.
 *
 * <p>Compilation and assembly reuse the compiler's own entry points
 * ({@code ghcjvm.compiler.Main --require-entry --jar}, {@code
 * ghcjvm.compiler.AssembleExecutable}) as bounded {@code java}
 * subprocesses on the pinned install trees under the build lease
 * ({@code -Xmx1g -XX:ActiveProcessorCount=4}); no JNI, {@code
 * Unsafe}, or private JVM APIs are involved. The validator step runs
 * the installed {@code python -B -m jstg2} fallback until JVM
 * validator parity; installed-Python paths are reused, never
 * rewired.
 *
 * <p>The driver makes no process-group or supervision claim (see
 * {@link Subprocess}): a timeout ends the direct child only.
 */
public final class DriverPipeline {
  /**
   * The build lease every build JVM runs under: heap 1g plus four
   * CPUs, exactly the reference build-JVM flags.
   */
  public static final List<String> BUILD_JVM_OPTS =
      List.of("-Xmx1g", "-XX:ActiveProcessorCount=4");

  /** The repo's own assembly flag enabling native access. */
  private static final String NATIVE_ACCESS_FLAG = "--enable-native-access=ALL-UNNAMED";

  /** Probe bound for the Java 25 version check. */
  private static final Duration JAVA_PROBE_TIMEOUT = Duration.ofSeconds(60);

  private DriverPipeline() {}

  /**
   * Runs the full pipeline; build failures become results, never throws.
   * The supported entry point is {@link SourceDriver#compile}.
   */
  public static SourceDriver.Result run(SourceDriver.Request request) {
    Diagnostics diagnostics = new Diagnostics();
    diagnostics.note("request", "source=" + request.sourceSpelling()
        + " cwd=" + request.invocationCwd()
        + " out=" + request.output()
        + " opt=" + request.opt()
        + " prune=" + request.prune());
    // Source/output identity refusal BEFORE discovery, staging, and any
    // stage: publishing would atomically REPLACE_EXISTING the output
    // path, so output==source would destroy the user's Haskell source.
    // Normalized-path equality catches ./ spellings; isSameFile catches
    // case/symlink aliases when the output already exists.
    Path sourceAbs = request.invocationCwd()
        .resolve(request.sourceSpelling()).toAbsolutePath().normalize();
    Path outputAbs = request.output().toAbsolutePath().normalize();
    if (sourceAbs.equals(outputAbs)) {
      return failed(request, diagnostics,
          "output is the source file (" + sourceAbs + "); refusing to overwrite it");
    }
    try {
      if (Files.exists(outputAbs) && Files.isSameFile(sourceAbs, outputAbs)) {
        return failed(request, diagnostics,
            "output aliases the source file (" + sourceAbs + "); refusing to overwrite it");
      }
    } catch (IOException e) {
      return failed(request, diagnostics, "cannot compare source and output: " + message(e));
    }
    Resources resources;
    try {
      resources = Resources.discover();
    } catch (IOException | IllegalStateException | IllegalArgumentException e) {
      return failed(request, diagnostics, "resource discovery: " + message(e));
    }
    diagnostics.note("resources", "home=" + resources.installHome()
        + " bootDocs=" + resources.bootDocs().size()
        + " frontend=" + resources.toolHashes().get("frontend"));
    try {
      checkJava25(resources);
    } catch (IOException e) {
      return failed(request, diagnostics, message(e));
    }

    Path tmp = null;
    Path publishStage = null;
    Path pruneStage = null;
    try {
      tmp = Files.createTempDirectory("jvm-unknown-java25-");
      publishStage = Publish.newPublishStage(request.output(), "staging");
      diagnostics.note("staging", tmp + " + " + publishStage);

      SourceCompile.Identity identity =
          SourceCompile.identify(request.sourceSpelling(), request.invocationCwd());
      SourceCompile.checkSpelling(identity, diagnostics);

      Path jstgDir = tmp.resolve("jstg");
      Path ghcDir = tmp.resolve("ghc");
      Files.createDirectories(jstgDir);
      Files.createDirectories(ghcDir);
      // Demo stdout contract (scripts/ghc_jvm.py parity): exactly
      // `Compiling <src>` / `Linking <out>`; nothing else on stdout.
      System.out.println(
          "Compiling " + Path.of(request.sourceSpelling()).getFileName());
      System.out.flush();
      diagnostics.mark("frontend");
      Subprocess.Outcome frontend = Subprocess.run(
          SourceCompile.frontendArgv(resources, identity, request.opt(), jstgDir, ghcDir),
          request.invocationCwd(),
          request.timeout(),
          frontendEnv(resources));
      diagnostics.done("frontend", "exit " + frontend.exit());
      requireStage("frontend", frontend, request.timeout());
      List<Path> freshDocs = collectDocuments(jstgDir);
      if (freshDocs.isEmpty()) {
        return failed(request, diagnostics, "frontend produced no JSTG document");
      }

      List<Path> bootDocs = bootPaths(resources);
      List<Path> allDocs;
      try {
        allDocs = Validation.validateAll(resources, bootDocs, freshDocs, diagnostics, request.timeout());
      } catch (Validation.RefusedException e) {
        diagnostics.note("refused", e.getMessage());
        return refused(request, diagnostics, e.getMessage());
      }

      Path programJar = tmp.resolve("program.jar");
      diagnostics.mark("compiler");
      Subprocess.Outcome compiled = Subprocess.run(
          compileArgv(resources, programJar, allDocs),
          resources.installHome(),
          request.timeout(),
          Map.of());
      diagnostics.done("compiler", "exit " + compiled.exit());
      requireStage("compiler", compiled, request.timeout());

      Path building = publishStage.resolve("out.jar");
      System.out.println("Linking " + request.output().getFileName());
      System.out.flush();
      diagnostics.mark("assembly");
      Subprocess.Outcome assembly = Subprocess.run(
          assembleArgv(resources, programJar, building),
          resources.installHome(),
          request.timeout(),
          Map.of());
      diagnostics.done("assembly", "exit " + assembly.exit());
      requireStage("assembly", assembly, request.timeout());

      Path staged = building;
      Path stagedDir = publishStage;
      if (request.prune()) {
        String attested = PruneSeam.validateOriginal(resources, building, diagnostics, request.timeout());
        pruneStage = Publish.newPublishStage(request.output(), "prune");
        Path prunedOut = pruneStage.resolve("out.jar");
        diagnostics.mark("prune");
        diagnostics.note("prune", "transforming attested original");
        try {
          staged = PruneSeam.pruneToStage(building, attested, prunedOut, diagnostics);
        } catch (Pruner.RefusedException e) {
          diagnostics.note("refused", e.getMessage());
          return refused(request, diagnostics, e.getMessage());
        } finally {
          diagnostics.done("prune", "staged " + prunedOut.getFileName());
        }
        stagedDir = pruneStage;
      }

      String sha = Publish.publish(staged, stagedDir, request.output().toAbsolutePath());
      if (stagedDir == publishStage) {
        publishStage = null;
      } else {
        pruneStage = null;
      }
      diagnostics.note("publish", request.output() + " sha256=" + sha);
      return ok(request, diagnostics, sha);
    } catch (IOException e) {
      return failed(request, diagnostics, message(e));
    } finally {
      if (tmp != null) {
        Publish.deleteTree(tmp);
        noteRemains(diagnostics, "tmp", tmp);
      }
      if (publishStage != null) {
        Publish.deleteTree(publishStage);
        noteRemains(diagnostics, "publish stage", publishStage);
      }
      if (pruneStage != null) {
        Publish.deleteTree(pruneStage);
        noteRemains(diagnostics, "prune stage", pruneStage);
      }
      diagnostics.emit(request.timings(), System.err);
    }
  }

  /**
   * Refuses every JDK that is not the pinned Java 25 profile: the
   * version probe must exit 0 and its first output line must name
   * major 25. Substring matching is not used.
   */
  private static void checkJava25(Resources resources) throws IOException {
    Subprocess.Outcome probe = Subprocess.run(
        List.of(resources.javaExe().toString(), "-version"),
        resources.installHome(),
        JAVA_PROBE_TIMEOUT,
        Map.of());
    String combined = (probe.stdout() == null ? "" : probe.stdout())
        + "\n"
        + (probe.stderr() == null ? "" : probe.stderr());
    String first = "";
    for (String line : combined.split("\n")) {
      if (!line.isBlank()) {
        first = line.strip();
        break;
      }
    }
    if (probe.timedOut() || probe.exit() != 0) {
      throw new IOException(resources.javaExe()
          + " -version failed (exit " + probe.exit() + "); refusing this JDK");
    }
    if (!first.matches(".*version \"25(?:[.\"]|$).*")) {
      throw new IOException("requires Java 25 (got: "
          + (first.isEmpty() ? "no version output" : first) + "); refusing other JDKs");
    }
  }

  /**
   * The frontend step's environment: sanitized, with the recorded
   * pinned tool roots prepended to {@code PATH} so a bare tool name
   * resolves to the declared toolchain even under a minimal ambient
   * {@code PATH}.
   */
  static Map<String, String> frontendEnv(Resources resources) {
    String recorded = String.join(File.pathSeparator, resources.frontendToolsDirs());
    String prior = Subprocess.sanitizedBase().get("PATH");
    String value = prior == null || prior.isEmpty()
        ? recorded
        : recorded + File.pathSeparator + prior;
    return Map.of("PATH", value);
  }

  /** Boot-library snapshot paths in index order. */
  private static List<Path> bootPaths(Resources resources) {
    List<Path> paths = new ArrayList<>();
    for (Resources.BootDoc doc : resources.bootDocs()) {
      paths.add(doc.path());
    }
    return List.copyOf(paths);
  }

  /** Exported JSTG documents, sorted for determinism. */
  private static List<Path> collectDocuments(Path jstgDir) throws IOException {
    List<Path> documents = new ArrayList<>();
    try (Stream<Path> entries = Files.list(jstgDir)) {
      for (Path entry : entries.sorted().toList()) {
        if (entry.getFileName().toString().endsWith(".jstg.json")) {
          documents.add(entry);
        }
      }
    }
    return List.copyOf(documents);
  }

  /**
   * A stage outcome must be a clean exit with complete diagnostics:
   * timeouts, over-cap output, lingered readers, and nonzero exits
   * all fail the build loudly. Capped output is never truncated
   * silently — the pipeline ignores no flag.
   */
  private static void requireStage(String stage, Subprocess.Outcome outcome, Duration timeout)
      throws IOException {
    if (outcome.timedOut()) {
      throw new IOException(stage + " timed out after " + timeout);
    }
    if (outcome.overCap()) {
      throw new IOException(stage + " output passed the cap; refusing on lost diagnostics");
    }
    if (outcome.readersLingered()) {
      throw new IOException(stage + " reader threads lingered; refusing on lost diagnostics");
    }
    if (outcome.exit() != 0) {
      // Demo parity (executable_step relays the FULL stage output to
      // stderr): the failure message carries complete bounded stage
      // diagnostics, never just the last line.
      throw new IOException(stage + " exited " + outcome.exit()
          + "\n--- stderr ---\n" + capped(outcome.stderr(), 16_384)
          + "\n--- stdout ---\n" + cappedTail(outcome.stdout(), 4_096));
    }
  }

  /**
   * {@code java <lease> -cp <compiler>:<rts>:<bcprov>
   * ghcjvm.compiler.Main --require-entry --jar OUT DOC...}.
   */
  private static List<String> compileArgv(
      Resources resources, Path programJar, List<Path> documents) {
    List<String> argv = new ArrayList<>();
    argv.add(resources.javaExe().toString());
    argv.addAll(BUILD_JVM_OPTS);
    argv.add("-cp");
    argv.add(PruneSeam.buildClasspath(resources));
    argv.add("ghcjvm.compiler.Main");
    argv.add("--require-entry");
    argv.add("--jar");
    argv.add(programJar.toAbsolutePath().toString());
    for (Path document : documents) {
      argv.add(document.toAbsolutePath().toString());
    }
    return List.copyOf(argv);
  }

  /**
   * {@code java <native-access> <lease> -cp ... AssembleExecutable
   * --program ... --rts ... --dep ... --native ... --licenses ... --out ...}.
   */
  private static List<String> assembleArgv(
      Resources resources, Path programJar, Path building) {
    List<String> argv = new ArrayList<>();
    argv.add(resources.javaExe().toString());
    argv.add(NATIVE_ACCESS_FLAG);
    argv.addAll(BUILD_JVM_OPTS);
    argv.add("-cp");
    argv.add(PruneSeam.buildClasspath(resources));
    argv.add("ghcjvm.compiler.AssembleExecutable");
    argv.add("--program");
    argv.add(programJar.toAbsolutePath().toString());
    argv.add("--rts");
    argv.add(resources.rtsClasses().toString());
    argv.add("--dep");
    argv.add(resources.bcprovJar().toString());
    argv.add("--native");
    argv.add(resources.nativeDir().toString());
    argv.add("--licenses");
    argv.add(resources.licensesDir().toString());
    argv.add("--out");
    argv.add(building.toAbsolutePath().toString());
    return List.copyOf(argv);
  }

  /**
   * Stage output for failure messages, bounded with an explicit omission
   * marker: head is kept (errors usually lead), the tail is kept, and the
   * dropped middle is counted, never silently lost.
   */
  private static String capped(String text, int bound) {
    String content = text == null ? "" : text;
    if (content.length() <= bound) {
      return content.isEmpty() ? "(no output)" : content;
    }
    int keep = bound / 2;
    int omitted = content.length() - 2 * keep;
    return content.substring(0, keep)
        + "\n[... " + omitted + " chars omitted ...]\n"
        + content.substring(content.length() - keep);
  }

  /** Bounded tail of stage output (see {@link #capped}). */
  private static String cappedTail(String text, int bound) {
    String content = text == null ? "" : text;
    if (content.length() <= bound) {
      return content.isEmpty() ? "(no output)" : content;
    }
    return "[... " + (content.length() - bound) + " leading chars omitted ...]\n"
        + content.substring(content.length() - bound);
  }

  private static String message(Exception e) {
    return e.getMessage() == null ? e.toString() : e.getMessage();
  }

  /** Notes an owned tree the cleanup pass could not fully remove. */
  private static void noteRemains(Diagnostics diagnostics, String label, Path tree) {
    if (Files.exists(tree)) {
      diagnostics.note("cleanup", "owned " + label + " remains: " + tree);
    } else {
      diagnostics.note("cleanup", "owned " + label + " removed");
    }
  }

  private static SourceDriver.Result ok(
      SourceDriver.Request request, Diagnostics diagnostics, String sha) {
    return new SourceDriver.Result(
        SourceDriver.Status.OK,
        request.output(),
        sha,
        "published " + request.output(),
        request.timings() ? diagnostics.timings() : Map.of());
  }

  private static SourceDriver.Result refused(
      SourceDriver.Request request, Diagnostics diagnostics, String reason) {
    return new SourceDriver.Result(
        SourceDriver.Status.REFUSED,
        null,
        null,
        reason,
        request.timings() ? diagnostics.timings() : Map.of());
  }

  private static SourceDriver.Result failed(
      SourceDriver.Request request, Diagnostics diagnostics, String reason) {
    return new SourceDriver.Result(
        SourceDriver.Status.FAILED,
        null,
        null,
        reason,
        request.timings() ? diagnostics.timings() : Map.of());
  }
}
