// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import java.nio.file.Path;
import java.util.Objects;

/**
 * Immutable source-compile request for the compiler-owned driver.
 *
 * <p>{@code sourceSpelling} is the user-facing spelling and is kept separate
 * from the resolved source identity; the frontend runs from
 * {@code invocationCwd} with an absolute owned output dir. Never normalized
 * away: native/JVM uncaught-mismatch diagnostics rely on the distinction.
 */
public final class Request {
  private final String sourceSpelling;
  private final Path invocationCwd;
  private final Path output;
  private final String opt;
  private final long timeoutMs;
  private final boolean timings;
  private final boolean prune;

  public Request(String sourceSpelling, Path invocationCwd, Path output,
      String opt, long timeoutMs, boolean timings, boolean prune) {
    this.sourceSpelling = Objects.requireNonNull(sourceSpelling, "sourceSpelling");
    this.invocationCwd = Objects.requireNonNull(invocationCwd, "invocationCwd");
    this.output = Objects.requireNonNull(output, "output");
    this.opt = Objects.requireNonNull(opt, "opt");
    this.timeoutMs = timeoutMs;
    this.timings = timings;
    this.prune = prune;
  }

  public String sourceSpelling() {
    return sourceSpelling;
  }

  public Path invocationCwd() {
    return invocationCwd;
  }

  public Path output() {
    return output;
  }

  public String opt() {
    return opt;
  }

  public long timeoutMs() {
    return timeoutMs;
  }

  public boolean timings() {
    return timings;
  }

  public boolean prune() {
    return prune;
  }
}
