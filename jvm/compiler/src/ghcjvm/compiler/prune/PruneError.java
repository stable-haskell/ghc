// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.prune;

/**
 * An unsafe, malformed, or unsupported pruning input.
 *
 * <p>Mirrors {@code PruneError} in {@code scripts/prune_executable_metadata.py}:
 * every refusal is a value-level rejection of the input, never a crash. Callers
 * report it on stderr and exit non-zero; the original artifact is left untouched.
 */
public final class PruneError extends RuntimeException {
  private static final long serialVersionUID = 1L;

  public PruneError(String message) {
    super(message);
  }

  public PruneError(String message, Throwable cause) {
    super(message, cause);
  }
}
