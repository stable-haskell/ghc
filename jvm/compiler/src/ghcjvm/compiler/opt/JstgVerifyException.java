// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.opt;

/**
 * Wave 28B: fail-closed structural violation of {@link JstgVerify},
 * carrying the exact binding/expression path of the violation.
 */
public final class JstgVerifyException extends IllegalStateException {
  private static final long serialVersionUID = 1L;

  /** The binding/expression path where verification failed. */
  private final String path;

  /** Create a violation at {@code path} with {@code detail}. */
  public JstgVerifyException(String path, String detail) {
    super("JSTG verify failed at " + path + ": " + detail);
    this.path = path;
  }

  /** The binding/expression path where verification failed. */
  public String path() {
    return path;
  }
}
