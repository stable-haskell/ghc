// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.driver;

import ghcjvm.validator.Finding;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.time.Duration;
import java.util.ArrayList;
import java.util.Collections;
import java.util.HexFormat;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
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
 * <p>Link builds fully validate libraries, but without re-running the
 * schema validator over unchanged boot bytes on every build: accepted
 * boot-document verdicts are memoized per process by content SHA-256
 * (see {@link #BOOT_MEMO_CAP}). The memo is sound because {@code
 * ghcjvm.validator.Validator.validate} is a pure function of the input
 * bytes (deterministic parse, rules, and evidence minted from the
 * document hash alone), so identical bytes always carry the identical
 * verdict. Historical receipts still never authorize validation — only
 * the bytes hashed before and after the validator run do: the boot
 * snapshot is fingerprinted before validation and re-fingerprinted
 * after, and any drift (a library changed mid-run, or became
 * unreadable) refuses the build. Fresh documents always run the full
 * validator; a cold JVM starts with an empty memo and validates
 * everything, so both lanes observe identical verdicts. The compiler
 * always receives every document, boot plus fresh, either way.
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

  /**
   * Per-process memo of accepted boot-document schema verdicts by
   * content SHA-256. Only valid verdicts are stored (a refusal throws,
   * so a refusal is never cached); a hit means the exact bytes were
   * already accepted by the full validator in this process, and the
   * verdict is replayed instead of re-running the schema pass.
   *
   * <p>Bounded LRU (far above the ~207-document boot snapshot):
   * eviction only costs a re-validation, never a wrong verdict, and
   * the shared verdict objects are immutable. Fresh documents never
   * consult this memo — they always run the full validator.
   */
  static final int BOOT_MEMO_CAP = 4096;

  private static final Map<String, ghcjvm.validator.Validation> BOOT_MEMO =
      Collections.synchronizedMap(new LinkedHashMap<>(512, 0.75f, true) {
        private static final long serialVersionUID = 1L;

        @Override
        protected boolean removeEldestEntry(Map.Entry<String, ghcjvm.validator.Validation> eldest) {
          return size() > BOOT_MEMO_CAP;
        }
      });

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
    // B-B3: the old `ordered` list existed only for its size in the
    // timeout messages; a plain total removes that accumulation with
    // byte-identical messages. See the B-B3 marker below.
    int total = bootDocs.size() + freshDocs.size();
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
    for (Path doc : bootDocs) {
      if (System.nanoTime() - deadlineNanos >= 0) {
        throw new RefusedException("validator-timeout",
            "validator budget " + timeout + " exhausted after " + done
                + " of " + total + " documents");
      }
      done++;
      byte[] bytes;
      try {
        bytes = Files.readAllBytes(doc);
      } catch (IOException e) {
        throw new RefusedException("library-unreadable", "cannot read " + doc);
      }
      // Immutable snapshot + pure validator: identical bytes carry the
      // identical verdict, so a per-process content-hash hit replays
      // the earlier acceptance instead of re-running the schema pass.
      // A miss (or an evicted entry) runs the full validator exactly
      // like before; refusals throw and are never memoized.
      String contentHash;
      try {
        contentHash = sha256Hex(bytes);
      } catch (IOException e) {
        throw new RefusedException("library-unreadable", "cannot hash " + doc);
      }
      if (BOOT_MEMO.get(contentHash) == null) {
        ghcjvm.validator.Validation result = ghcjvm.validator.Validator.validate(bytes);
        if (!result.isValid()) {
          throw new RefusedException("validator-refused",
              doc.getFileName() + ": " + firstFinding(result));
        }
        BOOT_MEMO.put(contentHash, result);
      }
    }
    for (Path doc : freshDocs) {
      if (System.nanoTime() - deadlineNanos >= 0) {
        throw new RefusedException("validator-timeout",
            "validator budget " + timeout + " exhausted after " + done
                + " of " + total + " documents");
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
    // B-B3 single-pass admission list: exactly presized for boot plus
    // fresh documents, so the copy never resizes. Order is unchanged.
    List<Path> all = new ArrayList<>(bootDocs.size() + freshDocs.size());
    all.addAll(bootDocs);
    all.addAll(freshDocs);
    diagnostics.note("validate", "admitted " + all.size() + " documents");
    return List.copyOf(all);
  }

  /** Hex SHA-256 of the exact validated bytes (the memo key). */
  private static String sha256Hex(byte[] bytes) throws IOException {
    try {
      MessageDigest digest = MessageDigest.getInstance("SHA-256");
      return HexFormat.of().formatHex(digest.digest(bytes));
    } catch (NoSuchAlgorithmException e) {
      throw new IOException("SHA-256 unavailable", e);
    }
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
    // B-B3: presized for the whole snapshot (no resize copies); the
    // order and refusal behavior are unchanged.
    List<String> hashes = new ArrayList<>(docs.size());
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
