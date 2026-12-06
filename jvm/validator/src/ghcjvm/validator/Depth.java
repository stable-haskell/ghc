// SPDX-License-Identifier: Apache-2.0
package ghcjvm.validator;

/**
 * Guards the validator's recursion depth.
 *
 * <p>The Python oracle raises its interpreter limit to 100&nbsp;000 while a
 * document validates and restores it afterwards
 * ({@code validate._deep_recursion}). The Java port runs the recursive walks
 * on a dedicated thread with a bounded stack (see {@link Validator}) and
 * refuses, with an attributed finding, past the same bound instead of
 * crashing the driver.
 */
final class Depth {
  /** Maximum live nesting depth, mirroring {@code RECURSION_LIMIT}. */
  static final int MAX_DEPTH = 100_000;

  private int current;

  void enter(String path) {
    if (current >= MAX_DEPTH) {
      throw new Exceeded(path);
    }
    current++;
  }

  void leave() {
    current--;
  }

  /** Thrown when nesting passes {@link #MAX_DEPTH}; converted to a finding. */
  static final class Exceeded extends RuntimeException {
    private static final long serialVersionUID = 1L;

    final String path;

    Exceeded(String path) {
      super("nesting exceeds the validator depth limit (".concat(Integer.toString(MAX_DEPTH)).concat(")"));
      this.path = path;
    }
  }
}
