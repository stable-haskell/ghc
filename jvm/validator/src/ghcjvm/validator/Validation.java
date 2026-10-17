// SPDX-License-Identifier: Apache-2.0
package ghcjvm.validator;

import java.util.List;
import java.util.Optional;

/**
 * The outcome of validating one JSTG document.
 *
 * <p>An empty finding list means the document is valid. Evidence (see
 * {@link Evidence}) exists only for valid documents: no receipt is minted
 * for a refusal, and old engine receipts are never relabeled.
 */
public final class Validation {
  private final List<Finding> findings;
  private final String evidence;

  Validation(List<Finding> findings, String evidence) {
    this.findings = List.copyOf(findings);
    if (isValid() != (evidence != null)) {
      throw new IllegalArgumentException("evidence is present exactly for valid documents");
    }
    this.evidence = evidence;
  }

  /** Whether the document was accepted (no findings). */
  public boolean isValid() {
    return findings.isEmpty();
  }

  /** The findings, ordered by rule; empty when valid. */
  public List<Finding> findings() {
    return findings;
  }

  /**
   * The versioned acceptance evidence, present only when valid. It binds the
   * engine, the schema hash, and the document bytes (see {@link Evidence}).
   */
  public Optional<String> evidence() {
    return Optional.ofNullable(evidence);
  }
}
