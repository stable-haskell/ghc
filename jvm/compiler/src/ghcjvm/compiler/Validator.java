// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import java.util.Objects;

/**
 * Independent Java validator over the finite versioned jstg2 contract.
 *
 * <p>Implementations must NOT reuse compiler Reader/Admission code and must
 * bind the schema hash, refusing unsupported schema changes with attributed
 * refusals. Fresh source is always validated; mutation across validation
 * refuses. Old Python-engine receipts never authorize JVM acceptance:
 * only explicitly versioned JVM engine/schema/dependency-bound evidence
 * minted after actual full validation counts.
 */
public interface Validator {
  /** Immutable validation outcome: accepted identity or attributed refusal. */
  final class Decision {
    private final boolean accepted;
    private final String identity;
    private final String phase;
    private final String rule;
    private final String path;

    private Decision(boolean accepted, String identity,
        String phase, String rule, String path) {
      this.accepted = accepted;
      this.identity = identity;
      this.phase = phase;
      this.rule = rule;
      this.path = path;
    }

    public static Decision accepted(String identity) {
      return new Decision(true,
          Objects.requireNonNull(identity, "identity"), "", "", "");
    }

    public static Decision refused(String phase, String rule, String path) {
      return new Decision(false, "",
          Objects.requireNonNull(phase, "phase"),
          Objects.requireNonNull(rule, "rule"),
          Objects.requireNonNull(path, "path"));
    }

    public boolean accepted() {
      return accepted;
    }

    public String identity() {
      return identity;
    }

    public String phase() {
      return phase;
    }

    public String rule() {
      return rule;
    }

    public String path() {
      return path;
    }
  }

  Decision validate(Request request, Resources resources);
}
