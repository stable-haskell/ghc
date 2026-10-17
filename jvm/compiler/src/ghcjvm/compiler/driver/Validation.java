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
 * Validation coordination: runs the install's own validator over the
 * snapshotted boot-library documents plus the fresh frontend export,
 * then hands every document to the compiler.
 *
 * <p>There is deliberately no driver-side validator copy: the lane is
 * the installed {@code jstg2} package ({@code python -B -m jstg2},
 * run with the install's validator home as its working directory and
 * the recorded {@code PYTHONPATH}), which stays until a JVM validator
 * reaches parity. The {@code -B} flag keeps the fingerprinted install
 * tree free of bytecode caches, exactly like the reference step.
 *
 * <p>This version fully validates libraries on every build: there is
 * no cache-reuse port, and historical receipts never authorize
 * validation — only the bytes hashed before and after the validator
 * run do. The boot snapshot is fingerprinted before validation and
 * re-fingerprinted after; any drift (a library changed mid-run, or
 * became unreadable) refuses the build. The compiler always receives
 * every document, boot plus fresh, either way.
 */
public final class Validation {
  private Validation() {}

  /** An attributed refusal naming the refusing validator step and reason. */
  public static final class RefusedException extends Exception {
    private final String refusalCode;

    public RefusedException(String refusalCode, String detail) {
      super("refused by validator [" + refusalCode + "]: " + detail);
      this.refusalCode = Objects.requireNonNull(refusalCode, "refusalCode");
    }

    /** Machine-readable refusal code from the validation step. */
    public String refusalCode() {
      return refusalCode;
    }
  }

  /**
   * Fully validates boot-library plus fresh documents. Returns every
   * document, boot first, for compilation.
   *
   * @throws RefusedException when the validator rejects the documents
   *     or the boot snapshot drifts across the validation run
   */
  public static List<Path> validateAll(
      Resources resources,
      List<Path> bootDocs,
      List<Path> freshDocs,
      Diagnostics diagnostics,
      Duration timeout)
      throws RefusedException, IOException {
    Objects.requireNonNull(resources, "resources");
    Objects.requireNonNull(bootDocs, "bootDocs");
    Objects.requireNonNull(freshDocs, "freshDocs");
    Objects.requireNonNull(diagnostics, "diagnostics");
    Objects.requireNonNull(timeout, "timeout");
    List<String> before = fingerprint(bootDocs);
    List<String> argv = new ArrayList<>();
    argv.add(resources.validatorPython().toString());
    argv.add("-B");
    argv.add("-m");
    argv.add("jstg2");
    for (Path doc : bootDocs) {
      argv.add(doc.toAbsolutePath().toString());
    }
    for (Path doc : freshDocs) {
      argv.add(doc.toAbsolutePath().toString());
    }
    diagnostics.mark("validator[full]");
    Subprocess.Outcome outcome = Subprocess.run(
        argv, resources.validatorHome(), timeout, validatorEnv(resources));
    diagnostics.done("validator[full]",
        "validated " + bootDocs.size() + " boot + " + freshDocs.size() + " fresh documents");
    if (outcome.timedOut()) {
      throw new IOException("validator timed out after " + timeout);
    }
    if (outcome.overCap()) {
      throw new IOException("validator output passed the cap; refusing on lost diagnostics");
    }
    if (outcome.readersLingered()) {
      throw new IOException("validator reader threads lingered; refusing on lost diagnostics");
    }
    if (outcome.exit() != 0) {
      throw new RefusedException("validator-refused", tail(outcome.stderr()));
    }
    List<String> after = fingerprint(bootDocs);
    if (!after.equals(before)) {
      throw new RefusedException(
          "library-changed", "library unreadable or changed during validation; refusing");
    }
    List<Path> all = new ArrayList<>(bootDocs);
    all.addAll(freshDocs);
    diagnostics.note("validate", "admitted " + all.size() + " documents");
    return List.copyOf(all);
  }

  /**
   * The validator step's environment: sanitized, plus the install's
   * recorded path prepended to any ambient {@code PYTHONPATH} —
   * exactly the reference validator environment.
   */
  static Map<String, String> validatorEnv(Resources resources) {
    String recorded = resources.validatorPythonPath();
    if (recorded.isEmpty()) {
      return Map.of();
    }
    String prior = Subprocess.sanitizedBase().get("PYTHONPATH");
    String value = prior == null || prior.isEmpty()
        ? recorded
        : recorded + File.pathSeparator + prior;
    return Map.of("PYTHONPATH", value);
  }

  /** Ordered SHA-256 of doc bytes; an unreadable doc refuses. */
  private static List<String> fingerprint(List<Path> docs) throws RefusedException {
    List<String> hashes = new ArrayList<>();
    for (Path doc : docs) {
      try {
        hashes.add(Resources.sha256Hex(doc));
      } catch (IOException e) {
        throw new RefusedException("library-unreadable", "cannot fingerprint " + doc);
      }
    }
    return List.copyOf(hashes);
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
