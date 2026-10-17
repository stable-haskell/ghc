// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.driver;

import java.io.IOException;
import java.nio.file.Path;
import java.util.Objects;

/**
 * The prune contract the driver coordinates with (owned by another slice).
 *
 * <p>Frozen shape: the attested immutable original snapshot and its SHA-256
 * go in, a staged artifact comes out, and only {@code bindings} and {@code
 * static_defs} entries may be filtered. The snapshot is never modified in
 * place. Like the validator, a concrete pruner is found by {@link
 * java.util.ServiceLoader} when the request asks for pruning; without one
 * the driver fails loudly rather than silently skipping the prune.
 */
public interface Pruner {
  /**
   * Filters one attested original snapshot into a staged artifact.
   *
   * @param originalSha256 hex SHA-256 attesting the snapshot's immutability
   * @param stagedOut driver-owned staging path receiving the filtered artifact
   * @return the staged artifact path
   */
  Path prune(Path originalSnapshot, String originalSha256, Path stagedOut) throws IOException;

  /** A refusal naming the pruner, snapshot, and attributed reason. */
  final class RefusedException extends IOException {
    private static final long serialVersionUID = 1L;
    private final String refusalCode;

    public RefusedException(String refusalCode, Path snapshot, String detail) {
      super("refused by pruner [" + refusalCode + "] at " + snapshot + ": " + detail);
      this.refusalCode = Objects.requireNonNull(refusalCode, "refusalCode");
    }

    /** Machine-readable refusal code from the pruner. */
    public String refusalCode() {
      return refusalCode;
    }
  }
}
