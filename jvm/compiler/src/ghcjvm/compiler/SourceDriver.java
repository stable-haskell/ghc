// SPDX-License-Identifier: Apache-2.0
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
 * {@code timings}, {@code prune}, {@code compileOnly}, {@code verbose},
 * {@code extraFrontendArgs}.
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
   * @param prune when true, the wired {@code driver.Pruner} adapter over
   *     {@code prune.Pruner#pruneProgramJar} filters the assembled JAR
   *     (after full production validation of the unchanged original);
   *     a pruner refusal fails the build loudly rather than silently
   *     skipping the prune
   * @param frontendCotune when true, the frontend also receives the
   *     selective W25 co-tuning passes ({@code -fdicts-strict},
   *     {@code -fspec-constr}, {@code -flate-dmd-anal}, {@code
   *     -funbox-small-strict-fields}) on top of {@code opt}. The CLI
   *     resolves the default by opt level (on at {@code -O1}/{@code -O2},
   *     off at {@code -O0}), so plain {@code -O0} keeps boot-archive
   *     {@code .hi} compatibility
   * @param compileOnly when true ({@code -c} / {@code -fno-link}), the
   *     compile-only lane runs instead: {@code .hs -> .jstg -> .class}
   *     plus {@code Loader.check}, with no {@code :Main.main} entry
   *     requirement, no Main-pruning, and no fat-JAR packaging. The thin
   *     compiler jar publishes directly as the output.
   * @param verbose when true ({@code -v}), progress chatter
   *     ({@code Compiling} / {@code Linking}) and stage output print;
   *     the default is quiet like {@code ghc}
   * @param extraFrontendArgs caller-supplied GHC flags forwarded
   *     verbatim to the frontend after {@code opt}: {@code -d},
   *     {@code -f}, {@code -W}, {@code -X} single tokens, the boolean
   *     {@code -w}/{@code -cpp}/{@code -haddock}/{@code -no-hs-main}/
   *     {@code -static}/{@code -hide-all-packages} shapes, joined
   *     {@code -D}/{@code -U}/{@code -I}/{@code -i} spellings,
   *     {@code -v<n>} verbosity, and value-taking
   *     {@code -package}/{@code -main-is}/{@code -outputdir}/
   *     {@code -odir}/{@code -hidir}/{@code -stubdir}/
   *     {@code -dumpdir}/{@code -optc}/... pairs; never null
   *     (an empty list keeps the argv byte-identical to the plain form)
   */
  public record Request(
      String sourceSpelling,
      Path invocationCwd,
      Path output,
      String opt,
      Duration timeout,
      boolean timings,
      boolean prune,
      boolean frontendCotune,
      boolean compileOnly,
      boolean verbose,
      java.util.List<String> extraFrontendArgs) {
    public Request {
      Objects.requireNonNull(sourceSpelling, "sourceSpelling");
      Objects.requireNonNull(invocationCwd, "invocationCwd");
      Objects.requireNonNull(output, "output");
      Objects.requireNonNull(opt, "opt");
      Objects.requireNonNull(timeout, "timeout");
      extraFrontendArgs = extraFrontendArgs == null
          ? java.util.List.of() : java.util.List.copyOf(extraFrontendArgs);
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
   * @param message human-readable summary; on {@code REFUSED} the attributed reason.
   *     An empty message means the diagnostics were already delivered verbatim
   *     (a frontend failure, whose exact stdout/stderr the pipeline forwarded,
   *     so the CLI prints nothing further).
   * @param timingsNanos per-phase elapsed nanos, present only when requested
   * @param exitCode the process exit the CLI must use for this outcome
   *     (0 published, 3 refused, 1 failed, or the frontend's own exit code
   *     when the frontend failed)
   */
  public record Result(
      Status status,
      Path output,
      String outputSha256,
      String message,
      Map<String, Long> timingsNanos,
      int exitCode) {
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

  /** Installed-program version line for {@code --version}. */
  public static final String VERSION =
      "jvm-unknown-java25-ghc-java 0.1.0-experimental "
          + "(target jvm-unknown-java25, profile: pinned GHC 9.14 + Temurin 25)";

  /**
   * CLI entry point. Exit codes: 0 published, 2 usage, 3 refused,
   * 1 failed, or the frontend's own exit code when the frontend failed
   * (its exact stdout/stderr are forwarded verbatim).
   */
  public static void main(String[] argv) {
    System.exit(run(argv));
  }

  /**
   * W25 selective frontend co-tuning passes, appended after {@code opt}.
   * W18-1 carried the first three; W25 adds {@code
   * -funbox-small-strict-fields} so strict unpacked fields (notably
   * {@code !Double}/{@code !Int} lanes landing in flat {@code Con}
   * shapes) unbox at the frontend.
   */
  public static final java.util.List<String> FRONTEND_COTUNE_FLAGS = java.util.List.of(
      "-fdicts-strict", "-fspec-constr", "-flate-dmd-anal", "-funbox-small-strict-fields");

  /**
   * W30 full {@code -O2} cross-module unfolding and specialization passes,
   * appended immediately after {@link #FRONTEND_COTUNE_FLAGS} when the
   * frontend runs co-tuned at {@code -O2} ({@code -fexpose-all-unfoldings}
   * for small-combinator cross-module unfoldings, {@code
   * -fspecialise-aggressively} for forced specialization). Never emitted
   * at {@code -O0}/{@code -O1} or when co-tuning is opted out.
   */
  public static final java.util.List<String> FRONTEND_O2_UNFOLDING_FLAGS = java.util.List.of(
      "-fexpose-all-unfoldings", "-fspecialise-aggressively");

  /**
   * Env override for selective frontend co-tuning: {@code =1} enables,
   * {@code =0} disables (the {@code --no-frontend-cotune} spelling at
   * the CLI level). An explicit CLI flag wins over the environment;
   * when neither is set the opt level decides (on at {@code -O1}/
   * {@code -O2}, off at {@code -O0}).
   */
  public static final String FRONTEND_COTUNE_ENV = "GHC_JVM_FRONTEND_COTUNE";

  /**
   * Boolean GHC flags forwarded verbatim to the frontend (WO-COMPILE-TRIAGE
   * root cause 1): standalone shapes the pinned frontend (real GHC)
   * validates loudly. {@code -v<n>} verbosity is handled separately
   * above; output-dir and package shapes live in
   * {@link #FRONTEND_VALUE_FLAGS}.
   */
  public static final java.util.Set<String> FRONTEND_BOOL_FLAGS = java.util.Set.of(
      "-w", "-cpp", "-haddock", "-no-haddock", "-no-hs-main",
      "-static", "-hide-all-packages");

  /**
   * Value-taking GHC flags forwarded verbatim with their value
   * (WO-COMPILE-TRIAGE root cause 2): the value token is consumed
   * with the flag, literally like GHC, so a directory or package
   * name is never misread as the source file. The driver's own owned
   * {@code -outputdir} follows them in the frontend argv, so artifacts
   * stay confined. {@code -optc}/ {@code -optP}/... (length &gt; 4)
   * are handled alongside these by prefix rule in {@link #run}.
   */
  public static final java.util.Set<String> FRONTEND_VALUE_FLAGS = java.util.Set.of(
      "-package", "-package-id", "-hide-package", "-trust", "-distrust",
      "-ignore-package", "-main-is", "-I", "-i",
      "-outputdir", "-odir", "-hidir", "-stubdir", "-dumpdir",
      "-hiedir", "-hpcdir", "-tmpdir",
      "-ohi", "-osuf", "-odsuf");

  /**
   * Resolve whether the frontend receives the co-tuning passes. An
   * explicit CLI choice wins; otherwise the environment ({@code =1}
   * enables, {@code =0} disables); otherwise the opt level decides:
   * co-tuning is on by default at {@code -O1} and {@code -O2}, never
   * at {@code -O0}.
   */
  static boolean resolveFrontendCotune(Boolean explicit, String opt) {
    if (explicit != null) {
      return explicit;
    }
    String env = System.getenv(FRONTEND_COTUNE_ENV);
    if ("1".equals(env)) {
      return true;
    }
    if ("0".equals(env)) {
      return false;
    }
    return !"-O0".equals(opt);
  }

  /**
   * Normalize a GHC {@code -O} spelling to the canonical opt level this
   * driver forwards to the frontend ({@code -O0}, {@code -O1}, or {@code
   * -O2}), mirroring {@code DynFlags} semantics: bare {@code -O} means
   * {@code -O1}, {@code -Onot}/{@code -O0} means {@code -O0}, and any
   * {@code -O<n>} with {@code n >= 2} clamps to {@code -O2} (so {@code
   * -O3+} behaves like GHC, which has no level above {@code -O2}).
   * Returns {@code null} for spellings that are not an {@code -O} flag
   * at all; malformed {@code -O} shapes (such as {@code -Ofoo} or {@code
   * -O-1}) are rejected by {@link #checkMalformedOpt} instead of
   * silently clamping.
   */
  static String normalizeOptLevel(String arg) {
    if (arg.equals("-O0") || arg.equals("-Onot")) {
      return "-O0";
    }
    if (arg.equals("-O") || arg.equals("-O1")) {
      return "-O1";
    }
    if (arg.equals("-O2")) {
      return "-O2";
    }
    if (arg.startsWith("-O") && arg.length() > 2) {
      String rest = arg.substring(2);
      boolean allDigits = !rest.isEmpty();
      for (int i = 0; i < rest.length(); i++) {
        if (!Character.isDigit(rest.charAt(i))) {
          allDigits = false;
          break;
        }
      }
      if (allDigits) {
        String stripped = rest.replaceFirst("^0+", "");
        if (stripped.isEmpty()) {
          return "-O0";
        }
        if (stripped.equals("1")) {
          return "-O1";
        }
        // Anything else numeric (2+) clamps to -O2, including digit
        // strings too large for int (still numerically >= 2).
        return "-O2";
      }
    }
    return null;
  }

  /**
   * Fail closed on malformed {@code -O} shapes ({@code -Ofoo}, {@code
   * -O-1}, ...): anything starting with {@code -O} that
   * {@link #normalizeOptLevel} does not accept is a usage error, never
   * a silent default.
   */
  static String checkMalformedOpt(String arg) {
    if (arg.startsWith("-O") && normalizeOptLevel(arg) == null) {
      return "unknown option: " + arg;
    }
    return null;
  }

  /**
   * CLI entry point shared with the resident warm worker (see {@code
   * ghcjvm.compiler.driver.ResidentSourceWorker}): parses {@code argv}
   * exactly like {@link #main} and runs the pipeline, returning the
   * process exit code instead of exiting. Public so the worker (a
   * different package) can invoke the identical CLI surface without a
   * duplicate parser.
   */
  public static int run(String[] argv) {
    String output = null;
    String opt = "-O1";
    double timeoutS = 1800;
    boolean timings = false;
    boolean prune = false;
    boolean compileOnly = false;
    boolean verbose = false;
    Boolean frontendCotuneOpt = null;
    String source = null;
    java.util.List<String> extraFrontendArgs = new java.util.ArrayList<>();
    for (int i = 0; i < argv.length; i++) {
      String arg = argv[i];
      // Verbosity is last-wins: -v / -v1+ select chatter, an explicit
      // -v0 stays quiet. Unknown -v spellings fall through to the
      // usage error below.
      if (arg.equals("-v") || arg.matches("-v[0-9]+")) {
        verbose = !arg.equals("-v0");
        continue;
      }
      switch (arg) {
        case "--help":
          System.out.print(USAGE);
          return 0;
        case "--version":
          System.out.println(VERSION + "; java: " + System.getProperty("java.version", "?"));
          return 0;
        case "-o":
          if (++i >= argv.length) {
            return usageError("missing value for -o");
          }
          output = argv[i];
          break;
        case "-c":
        case "-fno-link":
          compileOnly = true;
          break;
        case "-O0":
        case "-O1":
        case "-O2":
        case "-O":
        case "-Onot":
          opt = normalizeOptLevel(arg);
          break;
        case "--frontend-cotune":
          frontendCotuneOpt = true;
          break;
        case "--no-frontend-cotune":
          frontendCotuneOpt = false;
          break;
        case "--timeout":
          if (++i >= argv.length) {
            return usageError("missing value for --timeout");
          }
          try {
            timeoutS = Double.parseDouble(argv[i]);
          } catch (NumberFormatException e) {
            return usageError("bad --timeout value: " + argv[i]);
          }
          // Finite, positive, and within the CLI input bound: NaN,
          // infinities, non-positive values, and anything past the cap
          // are usage errors, never silent saturation into
          // Duration.ofMillis. The cap keeps timeoutS*1000 far inside
          // long arithmetic (1e6 s -> 1e9 ms); the Request constructor
          // stays as the positivity backstop.
          if (Double.isNaN(timeoutS) || Double.isInfinite(timeoutS) || timeoutS <= 0) {
            return usageError("--timeout must be finite positive seconds: " + argv[i]);
          }
          if (timeoutS > MAX_TIMEOUT_S) {
            return usageError("--timeout past the " + ((long) MAX_TIMEOUT_S)
                + "s input bound: " + argv[i]);
          }
          break;
        case "--timings":
          timings = true;
          break;
        case "--prune-metadata":
          prune = true;
          break;
        default:
          // GHC -O spellings beyond the exact case labels above (such
          // as -O3, which clamps to -O2 per DynFlags) normalize here;
          // malformed -O shapes (-Ofoo, -O-1) fail closed with exit 2.
          if (arg.startsWith("-O")) {
            String bad = checkMalformedOpt(arg);
            if (bad != null) {
              return usageError(bad);
            }
            opt = normalizeOptLevel(arg);
            break;
          }
          // WO-COMPILE-TRIAGE: frontend-bound GHC flags beyond the
          // -d/-f/-W/-X single tokens. Boolean shapes (-w, -cpp,
          // -haddock, -no-haddock, -no-hs-main, -static,
          // -hide-all-packages), -v<n> verbosity (handled above),
          // and joined -D/-U/-I/-i shapes ride verbatim -- the
          // frontend (real GHC) validates them loudly. Value-taking
          // shapes (-package/-main-is/-outputdir/-odir/-hidir/
          // -stubdir/-dumpdir/-ohi/... and -optc/-optP/...) consume
          // the next token with the flag, literally like GHC (even a
          // dash-led value such as -optc -O2 rides along; the frontend
          // validates it), so a directory or package name is never
          // misread as the source file. Only a missing value, and any
          // other unknown -o* shape that would otherwise cluster into
          // -o, fail closed with exit 2.
          if (FRONTEND_BOOL_FLAGS.contains(arg)
              || (arg.startsWith("-D") && arg.length() > 2)
              || (arg.startsWith("-U") && arg.length() > 2)
              || (arg.startsWith("-I") && arg.length() > 2)
              || (arg.startsWith("-i") && arg.length() > 2)) {
            extraFrontendArgs.add(arg);
            break;
          }
          if (FRONTEND_VALUE_FLAGS.contains(arg)
              || (arg.startsWith("-opt") && arg.length() > 4)) {
            if (i + 1 >= argv.length) {
              return usageError(arg + " needs a value");
            }
            extraFrontendArgs.add(arg);
            extraFrontendArgs.add(argv[++i]);
            break;
          }
          if (arg.startsWith("-o") && arg.length() > 2) {
            return usageError("unknown option: " + arg);
          }
          // GHC-namespaced single-token flags (-d, -f, -W, -X) are not
          // driver options: they travel verbatim to the frontend (which
          // is GHC and validates them loudly). Everything else starting
          // with a dash stays a usage error, exactly as before.
          // (-dumpdir takes a separate value, so it is consumed above,
          // never here; the remaining -d shapes are single tokens.)
          if (arg.startsWith("-d")
              || arg.startsWith("-f")
              || arg.startsWith("-W")
              || arg.startsWith("-X")) {
            extraFrontendArgs.add(arg);
            break;
          }
          if (arg.startsWith("-")) {
            return usageError("unknown option: " + arg);
          }
          if (source != null) {
            return usageError("only one source file is supported, got: " + arg);
          }
          source = arg;
          break;
      }
    }
    if (source == null) {
      return usageError("need one existing .hs file");
    }
    java.nio.file.Path cwd =
        java.nio.file.Path.of(System.getProperty("user.dir", ".")).toAbsolutePath();
    java.nio.file.Path src = cwd.resolve(source);
    if (!source.endsWith(".hs") || !java.nio.file.Files.isRegularFile(src)) {
      return usageError("need one existing .hs file, got: " + source);
    }
    String jarName = output != null ? output
        : src.getFileName().toString().replaceFirst("\\.hs$", "") + ".jar";
    java.nio.file.Path out = cwd.resolve(jarName).toAbsolutePath();
    // CLI-side identity refusal before any discovery or staging (the
    // pipeline re-checks with isSameFile for alias coverage).
    if (src.toAbsolutePath().normalize().equals(out.normalize())) {
      return usageError("output is the source file (" + src + "); refusing to overwrite it");
    }
    if (compileOnly && prune) {
      return usageError("-c cannot be combined with --prune-metadata");
    }
    boolean frontendCotune = resolveFrontendCotune(frontendCotuneOpt, opt);
    Request request;
    try {
      request = new Request(source, cwd, out, opt,
          Duration.ofMillis((long) (timeoutS * 1000)), timings, prune, frontendCotune,
          compileOnly, verbose, extraFrontendArgs);
    } catch (IllegalArgumentException e) {
      return usageError(e.getMessage());
    }
    Result result = compile(request);
    if (timings && !result.timingsNanos().isEmpty()) {
      result.timingsNanos().forEach(
          (phase, nanos) -> System.err.println("timings: " + phase + " " + nanos + "ns"));
    }
    switch (result.status()) {
      case OK:
        // Quiet by default: success prints nothing (the SHA stays in the
        // result and the timings record, never on stdout). Under -v the
        // pipeline already printed its Compiling / Linking phase lines.
        return 0;
      case REFUSED:
        System.err.println("refused: " + result.message());
        return result.exitCode();
      default:
        // A frontend failure delivers its diagnostics verbatim inside the
        // pipeline (empty message), so the CLI prints nothing further;
        // anything else reports loudly with zero silent failure.
        if (!result.message().isEmpty()) {
          System.err.println("failed: " + result.message());
        }
        return result.exitCode();
    }
  }

  /** CLI input bound for --timeout seconds (finite, long-ms-safe; see parse). */
  private static final double MAX_TIMEOUT_S = 1_000_000;

  private static final String USAGE =
      "usage: jvm-unknown-java25-ghc-java [--help] [--version] [-o OUT] [-O0|-O1|-O2]\n"
          + "       (also: -O (= -O1), -Onot (= -O0), -O<n> with n >= 2 clamps to -O2)\n"
          + "       [-c|-fno-link] [-v] [--timeout S] [--timings] [--prune-metadata]\n"
          + "       [--frontend-cotune|--no-frontend-cotune] Main.hs\n"
          + "  Compile Haskell source to an executable JAR (target jvm-unknown-java25).\n"
          + "  -c (or -fno-link) compiles only: .hs -> .jstg -> .class plus\n"
          + "  Loader.check, with no :Main.main entry, no Main-pruning, and no\n"
          + "  fat-JAR packaging; the thin compiler jar is the output.\n"
          + "  -v (or -v1+) prints progress chatter (Compiling/Linking); the\n"
          + "  default is quiet like ghc, and a frontend failure forwards the\n"
          + "  frontend's exact stdout/stderr verbatim.\n"
          + "  GHC-namespaced flags (-d, -f, -W, -X single tokens), boolean\n"
          + "  -w/-cpp/-haddock/-no-hs-main/-static/-hide-all-packages,\n"
          + "  joined -D/-U/-I/-i, -v<n>, and value-taking -package/\n"
          + "  -main-is/-outputdir/-odir/-hidir/-stubdir/-dumpdir/-ohi/\n"
          + "  -optc/... (with values) are forwarded verbatim to the\n"
          + "  frontend, which validates them; any other unknown option\n"
          + "  fails closed with exit 2.\n"
          + "  --frontend-cotune (or GHC_JVM_FRONTEND_COTUNE=1) appends the W25\n"
          + "  selective passes -fdicts-strict -fspec-constr -flate-dmd-anal\n"
          + "  -funbox-small-strict-fields; --no-frontend-cotune (or\n"
          + "  GHC_JVM_FRONTEND_COTUNE=0) withholds them. Default is co-tuned\n"
          + "  at -O1/-O2, plain at -O0. Exit codes: 0 published, 2 usage,\n"
          + "  3 validator/pruner refusal, 1 failure, or the frontend's own\n"
          + "  exit code when the frontend failed.\n";

  private static int usageError(String message) {
    System.err.println("jvm-unknown-java25-ghc-java: " + message);
    System.err.print(USAGE);
    return 2;
  }
}
