// SPDX-License-Identifier: Apache-2.0
// Placement note: this facade keeps the compiler-owned ghcjvm.compiler
// qualified name while living under driver/ with the rest of the slice, per
// the slice allowlist (new files only under driver/). The file-list build
// passes sources explicitly, so compilation is unaffected.
package ghcjvm.compiler;

import ghcjvm.compiler.driver.DriverPipeline;
import java.nio.file.Path;
import java.time.Duration;
import java.util.Map;
import java.util.Objects;

/**
 * Compiler-owned facade for standalone source builds (Goal 0028 driver slice).
 *
 * <p>This is the only entry point compilers and tooling use to turn a Haskell
 * source spelling into a published output artifact. It owns the frozen
 * driver-surface {@code Request} shape and delegates every stage to
 * {@link DriverPipeline}; only the driver atomically publishes the final
 * output.
 *
 * <p>Frozen request shape (DRIVER-SCOPE-ADOPTED): {@code sourceSpelling},
 * {@code invocationCwd}, {@code output}, {@code opt}, {@code timeout},
 * {@code timings}, {@code prune}.
 *
 * <p>Explicit non-goals of this version: no cache-reuse port (libraries are
 * fully validated every build; historical Python receipts never authorize JVM
 * validation), no process-group/supervision parity (the POSIX spawn/group seam
 * is undecided, see {@code driver} internals), and no Python on the Java path
 * (Python stays dev/oracle tooling).
 */
public final class SourceDriver {
  private SourceDriver() {}

  /**
   * A standalone source-build request.
   *
   * @param sourceSpelling the source path exactly as the caller spelled it;
   *     resolved against {@code invocationCwd} but never rewritten (the
   *     resolved identity is carried alongside, never substituted)
   * @param invocationCwd the caller's working directory; must be absolute.
   *     The frontend runs with this directory as its own CWD.
   * @param output the final artifact path; must be absolute. Only the driver
   *     publishes here, atomically.
   * @param opt optimization level spelling passed through to the frontend
   *     (for example {@code O0} or {@code O1})
   * @param timeout bound applied to each spawned subprocess
   * @param timings when true, per-phase timings are reported in the result
   *     and echoed to stderr
   * @param prune when true, a wired {@code Pruner} filters the exported
   *     units before compilation; without one the build fails loudly rather
   *     than silently skipping the prune
   */
  public record Request(
      String sourceSpelling,
      Path invocationCwd,
      Path output,
      String opt,
      Duration timeout,
      boolean timings,
      boolean prune) {
    public Request {
      Objects.requireNonNull(sourceSpelling, "sourceSpelling");
      Objects.requireNonNull(invocationCwd, "invocationCwd");
      Objects.requireNonNull(output, "output");
      Objects.requireNonNull(opt, "opt");
      Objects.requireNonNull(timeout, "timeout");
      if (sourceSpelling.isEmpty()) {
        throw new IllegalArgumentException("sourceSpelling must not be empty");
      }
      if (!invocationCwd.isAbsolute()) {
        throw new IllegalArgumentException("invocationCwd must be absolute: " + invocationCwd);
      }
      if (!output.isAbsolute()) {
        throw new IllegalArgumentException("output must be absolute: " + output);
      }
      if (timeout.isNegative() || timeout.isZero()) {
        throw new IllegalArgumentException("timeout must be positive: " + timeout);
      }
    }
  }

  /** Terminal build status. {@code REFUSED} always carries attribution. */
  public enum Status {
    /** Published. */
    OK,
    /** A validator or pruner refused with an attributed reason; nothing published. */
    REFUSED,
    /** Anything else; nothing published. */
    FAILED
  }

  /**
   * The outcome of {@link #compile}.
   *
   * @param status terminal status
   * @param output the requested final artifact path (present on {@code OK} only)
   * @param outputSha256 hex SHA-256 of the published artifact (null unless {@code OK})
   * @param message human-readable summary; on {@code REFUSED} the attributed reason
   * @param timingsNanos per-phase elapsed nanos, present only when requested
   */
  public record Result(
      Status status,
      Path output,
      String outputSha256,
      String message,
      Map<String, Long> timingsNanos) {
    public Result {
      Objects.requireNonNull(status, "status");
      Objects.requireNonNull(message, "message");
      timingsNanos = timingsNanos == null ? Map.of() : Map.copyOf(timingsNanos);
    }
  }

  /**
   * Runs the full pipeline: resource discovery, frontend export, validation,
   * compilation, assembly, and atomic publish. Never throws for build-level
   * failures; those are reported as {@link Status#REFUSED} or
   * {@link Status#FAILED} results. Only unchecked misuse (null request)
   * throws.
   */
  public static Result compile(Request request) {
    Objects.requireNonNull(request, "request");
    return DriverPipeline.run(request);
  }
}
