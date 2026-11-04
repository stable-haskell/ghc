// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.driver;

import java.io.File;
import java.io.IOException;
import java.nio.file.Path;
import java.time.Duration;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Objects;

/**
 * Opt-in metadata pruning on the compiled, assembled JAR.
 *
 * <p>Order is load-bearing and mirrors the reference prune step:
 * first the full production validation runs on the unchanged
 * original assembled bytes ({@code ghcjvm.rts.PrePruneValidate},
 * which attests their SHA-256); then the wired pruner filters to a
 * staged file bound to that exact attested SHA; finally the pipeline
 * atomically publishes the staged file. Pruning is strictly opt-in:
 * default builds publish the full export unchanged.
 *
 * <p>The transform itself belongs to the pruner lane
 * ({@code compiler/prune/**}): only {@code bindings} and {@code
 * static_defs} entries may be filtered, and everything else in the
 * archive stays intact. The driver consumes that lane through the
 * frozen {@link Pruner} interface only, wired directly to
 * {@code ghcjvm.compiler.prune.Pruner#pruneProgramJar}: a prune
 * request filters the assembled JAR bound to the attested SHA, and
 * a pruner refusal fails loudly rather than silently skipping the
 * prune.
 */
public final class PruneSeam {
  private PruneSeam() {}

  /**
   * Runs full production validation on the original assembled JAR and
   * returns its attested SHA-256.
   *
   * @throws IOException when validation fails, times out, loses
   *     diagnostics, or its attestation is unparseable
   */
  public static String validateOriginal(
      Resources resources, Path assembledJar, Diagnostics diagnostics, Duration timeout)
      throws IOException {
    Objects.requireNonNull(resources, "resources");
    Objects.requireNonNull(assembledJar, "assembledJar");
    Objects.requireNonNull(diagnostics, "diagnostics");
    Objects.requireNonNull(timeout, "timeout");
    List<String> argv = new ArrayList<>();
    argv.add(resources.javaExe().toString());
    argv.addAll(DriverPipeline.BUILD_JVM_OPTS);
    argv.add("-cp");
    argv.add(buildClasspath(resources));
    argv.add("ghcjvm.rts.PrePruneValidate");
    argv.add("--jar");
    argv.add(assembledJar.toAbsolutePath().toString());
    diagnostics.mark("prune-validate");
    Subprocess.Outcome outcome =
        Subprocess.run(argv, resources.installHome(), timeout, Map.of());
    diagnostics.done("prune-validate", "production validation of " + assembledJar.getFileName());
    if (outcome.timedOut()) {
      throw new IOException("prune validation timed out after " + timeout);
    }
    if (outcome.overCap()) {
      throw new IOException("prune validation output passed the cap; refusing on lost diagnostics");
    }
    if (outcome.readersLingered()) {
      throw new IOException(
          "prune validation reader threads lingered; refusing on lost diagnostics");
    }
    if (outcome.exit() != 0) {
      throw new IOException(
          "prune validation refused " + assembledJar.getFileName() + ": " + tail(outcome.stderr()));
    }
    String sha = attestationSha(outcome.stdout() + "\n" + outcome.stderr());
    if (sha == null) {
      throw new IOException("prune validation attestation unparseable");
    }
    diagnostics.note("prune-validate", "attested sha256=" + sha);
    return sha;
  }

  /**
   * Filters the attested original into a staged artifact through the
   * single wired pruner: an adapter over
   * {@code ghcjvm.compiler.prune.Pruner#pruneProgramJar}. A pruner
   * refusal fails loudly rather than silently skipping the prune.
   */
  public static Path pruneToStage(
      Path assembledJar, String attestedSha, Path stagedOut, Diagnostics diagnostics)
      throws IOException {
    Objects.requireNonNull(assembledJar, "assembledJar");
    Objects.requireNonNull(attestedSha, "attestedSha");
    Objects.requireNonNull(stagedOut, "stagedOut");
    Objects.requireNonNull(diagnostics, "diagnostics");
    Pruner pruner = new Pruner() {
      @Override
      public Path prune(Path originalSnapshot, String originalSha256, Path stagedArtifact)
          throws IOException {
        try {
          ghcjvm.compiler.prune.Pruner.pruneProgramJar(
              originalSnapshot, stagedArtifact, originalSha256);
        } catch (ghcjvm.compiler.prune.PruneError e) {
          throw new RefusedException("metadata-prune", originalSnapshot, e.getMessage());
        }
        return stagedArtifact;
      }
    };
    Path staged = pruner.prune(assembledJar, attestedSha, stagedOut);
    diagnostics.note("prune", "pruned " + assembledJar.getFileName() + " to " + staged.getFileName());
    return staged;
  }

  /** The compiler+RTS+provider classpath every build JVM runs on. */
  static String buildClasspath(Resources resources) {
    return resources.compilerJar()
        + File.pathSeparator
        + resources.rtsJar()
        + File.pathSeparator
        + resources.bcprovJar();
  }

  /**
   * The attested SHA from validator output: the last line that parses
   * as {@code {"validated":true,"jar":<string>,"sha256":<64hex>}}
   * wins. Structured JSON, never a regex; junk lines are ignored.
   */
  static String attestationSha(String output) {
    String sha = null;
    for (String line : output.split("\n")) {
      String trimmed = line.strip();
      if (!trimmed.startsWith("{\"validated\"")) {
        continue;
      }
      Object parsed;
      try {
        parsed = Json.parse(trimmed);
      } catch (IOException e) {
        continue;
      }
      if (!(parsed instanceof Map<?, ?> doc)) {
        continue;
      }
      if (!Boolean.TRUE.equals(doc.get("validated"))) {
        continue;
      }
      if (!(doc.get("jar") instanceof String)) {
        continue;
      }
      if (doc.get("sha256") instanceof String candidate
          && candidate.matches("[0-9a-f]{64}")) {
        sha = candidate;
      }
    }
    return sha;
  }

  /** Last capped line of stage output for failure messages. */
  private static String tail(String text) {
    String trimmed = text.strip();
    if (trimmed.isEmpty()) {
      return "(no output)";
    }
    int newline = trimmed.lastIndexOf('\n');
    String last = newline < 0 ? trimmed : trimmed.substring(newline + 1);
    return last.length() <= 500 ? last : last.substring(last.length() - 500);
  }
}
