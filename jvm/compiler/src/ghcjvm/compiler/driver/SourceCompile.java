// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.driver;

import ghcjvm.compiler.SourceDriver;
import java.io.IOException;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Objects;

/**
 * Source compile orchestration: frontend discovery of JSTG documents from a
 * caller-spelled source path.
 *
 * <p>The frontend runs with the request's {@code invocationCwd} as its own
 * working directory and receives the source path exactly as spelled, plus an
 * absolute {@code -i} include root (the source's parent, joined onto one
 * flag) and absolute driver-owned JSTG and GHC output directories. The caller's spelling is kept separate from
 * the resolved filesystem identity at every step: when the native resolved
 * path (symlinks, case, {@code ..}) differs from the spelled candidate, both
 * are recorded and the spelling is still what travels downstream and into
 * diagnostics. A native/JVM path mismatch is never normalized away.
 *
 * <p>Source-compile throughput: this stage builds frontend argv only
 * (pure string assembly, zero file I/O), so there is no index scan,
 * digest pass, or temp copy to streamline here; the hashing/streaming
 * work lives in the stages this argv feeds. The argv list itself is
 * exactly presized (no resizing copies while assembling).
 * See Note [Driver boot publish throughput] in {@code Resources}.
 */
public final class SourceCompile {
  private SourceCompile() {}

  /**
   * The two faces of a source: the caller's spelling and the filesystem's
   * answer. Downstream stages must use {@link #sourceSpelling} for identity
   * and display; {@link #resolved} exists so a mismatch can be reported,
   * never to rewrite the spelling.
   */
  public record Identity(
      String sourceSpelling, Path invocationCwd, Path candidate, Path resolved) {
    public Identity {
      Objects.requireNonNull(sourceSpelling, "sourceSpelling");
      Objects.requireNonNull(invocationCwd, "invocationCwd");
      Objects.requireNonNull(candidate, "candidate");
      Objects.requireNonNull(resolved, "resolved");
    }
  }

  /**
   * Resolves the spelling against the invocation directory.
   *
   * <p>Note [Bare multimod tops resolve like GHC targets]. Upstream
   * {@code multimod_compile} passes its top as a bare module name
   * ({@code ghc --make ClosedFam1}), so the entry keeps the caller
   * spelling while the resolved identity tries the same GHC-style
   * suffix guessing as the CLI ({@link
   * SourceDriver#resolveSourceOperand}: the path itself when it names
   * an existing regular file, else the spelling with a Haskell
   * suffix). The single shared rule means the resident worker and
   * the cold CLI accept exactly the same spellings; only regular
   * files resolve, never directories. Every entry consumer resolves
   * through this one rule: the CLI entry selection ({@code
   * SourceDriver}, which prefers an explicitly suffixed spelling and
   * otherwise takes the first resolving spelling), the pipeline
   * source/output identity refusal ({@code DriverPipeline}, which
   * compares the resolved file so a bare top plus {@code -o} stem
   * stays legal), and the pre-discovery gate reads ({@code
   * PureThPhaseHook}, which classifies the resolved file while
   * keeping the caller spelling for attribution). An unresolvable
   * spelling always falls back to the spelling itself, so the
   * frontend (or identify) still owns the missing-file diagnostic
   * and no gate invents one.
   */
  public static Identity identify(String sourceSpelling, Path invocationCwd)
      throws IOException {
    Path candidate = invocationCwd.resolve(sourceSpelling).normalize();
    Path resolved = SourceDriver.resolveSourceOperand(invocationCwd, sourceSpelling);
    if (resolved == null) {
      throw new IOException(
          "source not found: " + sourceSpelling + " (from " + invocationCwd + ")");
    }
    return new Identity(sourceSpelling, invocationCwd, candidate, resolved);
  }

  /** The absolute {@code -i} include root: the spelled candidate's parent. */
  public static Path sourceParent(Identity identity) throws IOException {
    Path parent = identity.candidate().toAbsolutePath().getParent();
    if (parent == null) {
      throw new IOException("source has no parent directory: " + identity.sourceSpelling());
    }
    return parent;
  }

  /**
   * Records a diagnostic when the resolved identity differs from the spelled
   * candidate. The spelling still travels downstream unchanged.
   */
  public static void checkSpelling(Identity identity, Diagnostics diagnostics) {
    if (!identity.candidate().equals(identity.resolved())) {
      diagnostics.note(
          "source-spelling",
          "spelling kept as given; resolved identity differs: spelled="
              + identity.candidate()
              + " resolved="
              + identity.resolved());
    } else {
      diagnostics.note("source-spelling", "spelling matches resolved identity");
    }
  }

  /**
   * Frontend argv, exactly the reference executable op's frontend step:
   * the executable, {@code --jstg-out} JSTG dir, the bare opt level, {@code
   * -no-link}, {@code -outputdir} over a driver-owned directory, the
   * include root joined onto {@code -i} (one argument, never separated),
   * and the source by its original spelling. The caller runs this with
   * the request's {@code invocationCwd} as the child working directory
   * and the recorded frontend tool roots prepended to {@code PATH}.
   */
  public static List<String> frontendArgv(
      Resources resources, Identity identity, String opt, Path jstgOutDir, Path ghcOutDir) {
    return frontendArgv(resources, identity, opt, false, jstgOutDir, ghcOutDir);
  }

  /**
   * W25 co-tuning overload: when {@code frontendCotune} is true, the
   * selective passes ({@code -fdicts-strict}, {@code -fspec-constr},
   * {@code -flate-dmd-anal}, {@code -funbox-small-strict-fields}) are
   * appended right after {@code opt}, keeping the default ({@code false})
   * argv byte-identical to the plain form above. W30: at {@code -O2} the
   * full cross-module unfolding passes ({@link
   * SourceDriver#FRONTEND_O2_UNFOLDING_FLAGS}) follow immediately after
   * the co-tuning passes; with {@code frontendCotune} false (opt-out)
   * neither set is emitted at any opt level.
   */
  public static List<String> frontendArgv(
      Resources resources,
      Identity identity,
      String opt,
      boolean frontendCotune,
      Path jstgOutDir,
      Path ghcOutDir) {
    return frontendArgv(resources, identity, opt, frontendCotune, true, jstgOutDir, ghcOutDir);
  }

  /**
   * Verbosity overload: when {@code verbose} is false, {@code -v0} is
   * appended so the frontend's {@code [i of n] Compiling} progress stays
   * silent. Callers pass false only for explicitly silenced builds (see
   * Note [Frontend verbosity defaults to the {@code ghc} binary] in
   * {@code SourceDriver.Request}): an unset verbosity flag arrives here
   * as true, leaving the frontend at its {@code ghc}-binary default
   * (progress for multi-module builds, silence for single-module ones),
   * so testsuite goldens carrying upstream {@code --make} progress keep
   * matching. Warnings and errors print in every mode, since they are
   * diagnostics rather than progress. With {@code verbose} true the argv
   * is byte-identical to the plain form above.
   */
  public static List<String> frontendArgv(
      Resources resources,
      Identity identity,
      String opt,
      boolean frontendCotune,
      boolean verbose,
      Path jstgOutDir,
      Path ghcOutDir) {
    return frontendArgv(resources, identity, opt, frontendCotune, verbose,
        List.of(), jstgOutDir, ghcOutDir);
  }

  /**
   * Passthrough overload: {@code extraFrontendArgs} are caller-supplied
   * GHC-namespaced flags ({@code -d}, {@code -f}, {@code -W}, {@code -X}
   * single tokens) appended verbatim after the co-tuning passes and
   * before {@code -no-link}; the frontend (GHC) validates them loudly.
   * The driver-level {@code -fpureth} / {@code -fno-pureth} spellings
   * are the one exception: the gate consumes them, so they never ride
   * to GHC. An empty list keeps the argv byte-identical to the
   * verbosity overload above. {@code ghcOutDir} travels as given (never
   * absolutized): GHC renders it verbatim in {@code [i of n] Compiling}
   * progress, so the pipeline passes the invocation directory itself
   * ({@code .}) for verbose stock-identical relative paths, and an
   * owned absolute scratch dir when quiet (rendering invisible).
   */
  public static List<String> frontendArgv(
      Resources resources,
      Identity identity,
      String opt,
      boolean frontendCotune,
      boolean verbose,
      List<String> extraFrontendArgs,
      Path jstgOutDir,
      Path ghcOutDir) {
    return frontendArgv(resources, identity, opt, frontendCotune, verbose,
        extraFrontendArgs, List.of(), jstgOutDir, ghcOutDir);
  }

  /**
   * Redundant-operand overload: {@code extraSourceOperands} are further
   * spellings of the entry source (typed order, entry excluded),
   * appended after the entry spelling as additional frontend targets so
   * GHC itself reports the duplicate. Empty for the single-source case.
   */
  public static List<String> frontendArgv(
      Resources resources,
      Identity identity,
      String opt,
      boolean frontendCotune,
      boolean verbose,
      List<String> extraFrontendArgs,
      List<String> extraSourceOperands,
      Path jstgOutDir,
      Path ghcOutDir) {
    // Exact capacity: 3 for the launcher triple, 1 for the opt level,
    // the co-tuning and unfolding passes when armed, every extra flag
    // and operand, 5 for the fixed tail (-no-link, -outputdir pair,
    // -i root, source), and the quiet -v0 when silenced — so the list
    // never resizes while assembling. See Note [Driver boot publish
    // throughput] in {@code Resources}.
    boolean unfolding = frontendCotune && "-O2".equals(opt);
    List<String> argv = new ArrayList<>(10
        + (frontendCotune ? SourceDriver.FRONTEND_COTUNE_FLAGS.size() : 0)
        + (unfolding ? SourceDriver.FRONTEND_O2_UNFOLDING_FLAGS.size() : 0)
        + extraFrontendArgs.size()
        + extraSourceOperands.size()
        + (verbose ? 0 : 1));
    argv.add(resources.frontendExe().toString());
    argv.add("--jstg-out");
    argv.add(jstgOutDir.toAbsolutePath().toString());
    argv.add(opt);
    if (frontendCotune) {
      argv.addAll(SourceDriver.FRONTEND_COTUNE_FLAGS);
      if ("-O2".equals(opt)) {
        argv.addAll(SourceDriver.FRONTEND_O2_UNFOLDING_FLAGS);
      }
    }
    for (String extra : extraFrontendArgs) {
      String flag = Objects.requireNonNull(extra, "extraFrontendArgs element");
      // Driver-level PureTH spellings never reach GHC (which would
      // reject them): the beforeFrontend gate consumes them. See Note
      // [PureTH default-on fast-fail wiring] in {@code PureThPhaseHook}.
      if (PureThPhaseHook.PURETH_OPT_IN.equals(flag)
          || PureThPhaseHook.PURETH_OPT_OUT.equals(flag)) {
        continue;
      }
      argv.add(flag);
    }
    argv.add("-no-link");
    argv.add("-outputdir");
    argv.add(ghcOutDir.toString());
    argv.add("-i" + sourceParentUnchecked(identity).toString());
    argv.add(identity.sourceSpelling());
    for (String operand : extraSourceOperands) {
      argv.add(Objects.requireNonNull(operand, "extraSourceOperands element"));
    }
    if (!verbose) {
      argv.add("-v0");
    }
    return List.copyOf(argv);
  }

  /**
   * The absolute {@code -i} include root, or the spelling when the
   * source has no parent directory (the frontend then reports the real
   * error; the driver invents none).
   */
  private static Path sourceParentUnchecked(Identity identity) {
    try {
      return sourceParent(identity);
    } catch (IOException e) {
      return identity.candidate().toAbsolutePath();
    }
  }
}
