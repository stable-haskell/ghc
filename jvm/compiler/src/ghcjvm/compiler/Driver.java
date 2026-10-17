// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import java.nio.file.Path;

/**
 * Compiler-owned driver seam. The Driver alone atomically publishes the
 * final output: resource discovery, source compile, validation
 * coordination, assembly, diagnostics, bounded subprocesses with owned
 * cleanup, optional pruning, and atomic publish.
 *
 * <p>Production supervision claims wait for the agreed process-group seam;
 * until then no supervised-production guarantees are made.
 */
public interface Driver {
  /**
   * Runs the full pipeline for {@code request} under {@code resources} and
   * atomically publishes the final output, returning its path. Staging uses
   * random CREATE_NEW same-FS names with hashing before rename; every
   * failure path cleans up with no partials.
   */
  Path execute(Request request, Resources resources) throws Exception;
}
