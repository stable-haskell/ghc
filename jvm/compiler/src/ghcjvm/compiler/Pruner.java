// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import java.nio.file.Path;

/**
 * Metadata pruner over the compiled ASSEMBLED jar (never per-JSTG).
 *
 * <p>Implementations first run full PrePruneValidate attestation of the
 * unchanged original (immutable production JarMain/Linker original-SHA),
 * then apply the metadata ZIP transform to bindings/static_defs payloads
 * only, retaining all other payloads byte-identical, and return a staged
 * artifact. Atomic publication stays Driver-owned.
 */
public interface Pruner {
  /**
   * Validates then prunes {@code assembledJar} (already compiler-produced),
   * writing the pruned copy to a Driver-owned staged path which is
   * returned. Refuses (rather than partially writing) on any attestation
   * or transform failure.
   */
  Path prune(Path assembledJar, Resources resources) throws Exception;
}
