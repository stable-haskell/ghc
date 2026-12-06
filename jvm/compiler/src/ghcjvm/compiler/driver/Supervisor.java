// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.driver;

import java.nio.file.Path;
import java.time.Duration;
import java.util.ArrayList;
import java.util.List;
import java.util.Objects;

/**
 * Adopted process-supervisor seam (C helper, compiler-owned).
 *
 * <p>Builds the {@code supervisor --timeout-ms N --cpu-seconds N --
 * ABSOLUTE_TOOL ARGS...} argv. Exit interpretation deliberately lives
 * with the helper's own failure protocol, not here: READY is emitted
 * before exec, so a bare exit code (124, 127, or any other) proves
 * nothing by itself, and Java has no access to the C-internal READY
 * pipe. Callers retain raw diagnostics and make no claim the helper
 * does not make. Never invents PGIDs, never signals numeric group
 * leaders, never touches zombie state.
 */
public final class Supervisor {
  private Supervisor() {}

  /**
   * Argv for the adopted helper CLI. {@code toolArgv} must start with an
   * absolute tool path; the caller keeps the stdin control open during
   * the run (EOF cancels), covers the drain with the deadline, and
   * applies the 16MiB refusal / 2s post-kill contract.
   */
  public static List<String> argv(
      Path supervisorBin, Duration timeout, long cpuSeconds, List<String> toolArgv) {
    Objects.requireNonNull(supervisorBin, "supervisorBin");
    Objects.requireNonNull(timeout, "timeout");
    Objects.requireNonNull(toolArgv, "toolArgv");
    if (toolArgv.isEmpty()) {
      throw new IllegalArgumentException("toolArgv must not be empty");
    }
    if (timeout.isNegative() || timeout.isZero()) {
      throw new IllegalArgumentException("timeout must be positive: " + timeout);
    }
    if (cpuSeconds <= 0) {
      throw new IllegalArgumentException("cpuSeconds must be positive: " + cpuSeconds);
    }
    Path tool = Path.of(toolArgv.get(0));
    if (!tool.isAbsolute()) {
      throw new IllegalArgumentException("tool must be absolute: " + tool);
    }
    // B-B3 presized argv: the six fixed flags plus every tool word, so
    // the builder never resizes while assembling. Order is unchanged.
    List<String> argv = new ArrayList<>(6 + toolArgv.size());
    argv.add(supervisorBin.toString());
    argv.add("--timeout-ms");
    argv.add(Long.toString(timeout.toMillis()));
    argv.add("--cpu-seconds");
    argv.add(Long.toString(cpuSeconds));
    argv.add("--");
    argv.addAll(toolArgv);
    return List.copyOf(argv);
  }
}
