// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.driver;

import ghcjvm.validator.Finding;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Duration;
import java.util.ArrayList;
import java.util.List;
import java.util.Objects;

/**
 * Validation coordination: runs the independent in-process JVM
 * validator over the snapshotted boot-library documents plus the
 * fresh frontend export, then hands every document to the compiler.
 *
 * <p>There is deliberately no Python on this path and no driver-side
 * validator copy: the lane is {@code ghcjvm.validator}, which binds
 * the schema hash and refuses unsupported schema changes with
 * attributed refusals. The old Python install is preserved separately
 * until parity and never executed here.
 *
 * <p>This version fully validates libraries on every link build: there
 * is no cache-reuse port, and historical receipts never authorize
 * validation — only the bytes hashed before and after the validator
 * run do. The boot snapshot is fingerprinted before validation and
 * re-fingerprinted after; any drift (a library changed mid-run, or
 * became unreadable) refuses the build. The compiler always receives
 * every document, boot plus fresh, either way.
 *
 * <p>The compile-only lane ({@code -c}) instead uses
 * {@link #validateFresh}: the install-tree boot snapshot was already
 * hashed at discovery ({@code Resources} refuses a changed library
 * before any stage runs), so re-running the full schema validator
 * over every boot document on each single-module compile would
 * dominate the build. Only the fresh export runs the validator; the
 * boot snapshot is still fingerprinted before and after to refuse
 * mid-run drift.
 */
public final class Validation {
  private Validation() {}

  /** An attributed refusal naming the refusing validator step and reason. */
  public static final class RefusedException extends Exception {
    private static final long serialVersionUID = 1L;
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
   * Compile-only validation (FIX-CLI3-FAST-C): validates the fresh
   * frontend export only and returns it. The boot snapshot is
   * fingerprinted before and after (cheap content hashing, not schema
   * validation) so a library that changes mid-run still refuses the
   * build; a validator refusal on a fresh document names it exactly
   * like {@link #validateAll} does.
   *
   * @throws RefusedException when the validator rejects a fresh
   *     document or the boot snapshot drifts across the validation run
   */
  public static List<Path> validateFresh(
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
    long deadlineNanos;
    try {
      deadlineNanos = Math.addExact(System.nanoTime(), timeout.toNanos());
    } catch (ArithmeticException e) {
      deadlineNanos = Long.MAX_VALUE;
    }
    diagnostics.mark("validator[fresh]");
    int done = 0;
    for (Path doc : freshDocs) {
      if (System.nanoTime() - deadlineNanos >= 0) {
        throw new RefusedException("validator-timeout",
            "validator budget " + timeout + " exhausted after " + done
                + " of " + freshDocs.size() + " documents");
      }
      done++;
      byte[] bytes;
      try {
        bytes = Files.readAllBytes(doc);
      } catch (IOException e) {
        throw new RefusedException("library-unreadable", "cannot read " + doc);
      }
      ghcjvm.validator.Validation result = ghcjvm.validator.Validator.validate(bytes);
      if (!result.isValid()) {
        throw new RefusedException("validator-refused",
            doc.getFileName() + ": " + firstFinding(result));
      }
    }
    diagnostics.done("validator[fresh]",
        "validated " + freshDocs.size() + " fresh documents");
    List<String> after = fingerprint(bootDocs);
    if (!after.equals(before)) {
      throw new RefusedException(
          "library-changed", "library unreadable or changed during validation; refusing");
    }
    diagnostics.note("validate", "admitted " + freshDocs.size() + " fresh documents");
    return List.copyOf(freshDocs);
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
    List<Path> ordered = new ArrayList<>(bootDocs);
    ordered.addAll(freshDocs);
    // The timeout is a real bound, enforced at document granularity on
    // this thread: no worker is started, so none can be left active.
    // A hard per-run kill belongs to the future validator-CLI-under-
    // supervisor seam; until then a pathological single document can
    // only overrun its own read, never run past the next boundary.
    long deadlineNanos;
    try {
      deadlineNanos = Math.addExact(System.nanoTime(), timeout.toNanos());
    } catch (ArithmeticException e) {
      deadlineNanos = Long.MAX_VALUE;
    }
    diagnostics.mark("validator[full]");
    int done = 0;
    for (Path doc : ordered) {
      if (System.nanoTime() - deadlineNanos >= 0) {
        throw new RefusedException("validator-timeout",
            "validator budget " + timeout + " exhausted after " + done
                + " of " + ordered.size() + " documents");
      }
      done++;
      byte[] bytes;
      try {
        bytes = Files.readAllBytes(doc);
      } catch (IOException e) {
        throw new RefusedException("library-unreadable", "cannot read " + doc);
      }
      ghcjvm.validator.Validation result = ghcjvm.validator.Validator.validate(bytes);
      if (!result.isValid()) {
        throw new RefusedException("validator-refused",
            doc.getFileName() + ": " + firstFinding(result));
      }
    }
    diagnostics.done("validator[full]",
        "validated " + bootDocs.size() + " boot + " + freshDocs.size() + " fresh documents");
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

  /** First finding as phase/rule/path attribution for the refusal. */
  private static String firstFinding(ghcjvm.validator.Validation result) {
    if (result.findings().isEmpty()) {
      return "invalid document, no findings recorded";
    }
    Finding first = result.findings().get(0);
    return first.rule() + " " + first.path() + ": " + first.message();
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
