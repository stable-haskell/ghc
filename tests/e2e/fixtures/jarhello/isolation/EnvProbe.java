// SPDX-License-Identifier: Apache-2.0
package jarhello;

/**
 * Harness-level environment probe (NOT the packaged launcher).
 *
 * <p>Prints one {@code NAME=value} line per argv entry, where {@code value} is
 * the process environment's value for {@code NAME} or the literal
 * {@code <UNSET>} when absent. The isolation leg uses this to prove through
 * the real child path that sanitized project/Nix/tmp-build variables do not
 * leak into the packaged run's environment. A benign passthrough variable is
 * always probed alongside as a positive control. Stdout contract: exactly one
 * line per argument; stderr stays empty, status 0.
 */
public final class EnvProbe {
  private EnvProbe() {}

  public static void main(String[] argv) {
    StringBuilder sb = new StringBuilder();
    for (String name : argv) {
      String value = System.getenv(name);
      sb.append(name).append('=');
      sb.append(value == null ? "<UNSET>" : value).append('\n');
    }
    System.out.print(sb.toString());
    System.out.flush();
  }
}
