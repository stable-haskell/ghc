// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.driver.CcsProfPhaseHook;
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
   * @param verbose when true ({@code -v}), GHC's own progress and
   *     stage output print; the default leaves the frontend at its
   *     {@code ghc}-binary default (see the {@code Request} note)
   * @param extraFrontendArgs caller-supplied GHC flags forwarded
   *     verbatim to the frontend after {@code opt}: {@code -d},
   *     {@code -f}, {@code -W}, {@code -X} single tokens (the
   *     namespaced-token rule below, so the w268 check/warning lane
   *     {@code -Wunused-packages}, {@code -Wunused-imports},
   *     {@code -Wall-missed-specialisations},
   *     {@code -Wmissed-specialisations}, {@code -Wdefault} /
   *     {@code -Weverything} variants, and
   *     {@code -fmax-relevant-binds=<n>} / {@code -fno-max-relevant-binds}
   *     ride exactly like the adapter/native-CLI spellings, with the
   *     frontend validating each loudly; the w274 diagnostic booleans
   *     {@code -Werror} / {@code -Wwarnings-deprecations} /
   *     {@code -fshow-warning-groups} /
   *     {@code -fno-diagnostics-show-caret} (and negations) ride the
   *     exact-match {@code FRONTEND_BOOL_FLAGS} lane verbatim, so
   *     frontend stderr stays byte-identical to stock GHC; the w276
   *     should_fail typechecker spellings {@code -fdefer-type-errors}
   *     (and defer negations), {@code -Wmissing-signatures},
   *     {@code -Wdeferred-type-errors}, incomplete-pattern flags and
   *     {@code -Werror=}/{@code -Wwarn=} groups ride the same lane; the
   *     w277 compat/unused-packages/category/TH spellings
   *     ({@code -Wcompat}, {@code -Wunused-packages},
   *     {@code -Wdeprecations}, {@code -Werror=warnings-deprecations},
   *     {@code -XTemplateHaskell}/{@code -XExplicitForAll} and negations)
   *     ride the same lane; the w280 completions
   *     ({@code -Werror=deprecations} category,
   *     {@code -Wdeprecated-flags}/{@code -Wdeprecated-pragmas} groups,
   *     missing-local/exported-signatures payloads,
   *     {@code -Werror=all}, {@code -Wtyped-holes},
   *     {@code -ferror-spans}, operator-whitespace groups, and the
   *     empty-payload {@code -Werror=}/{@code -Wwarn=}/
   *     {@code -Wno-error=}/{@code -W=} missing-argument lane) ride
   *     the same lane), the boolean
   *     {@code -w}/{@code -cpp}/{@code -haddock}/{@code -no-hs-main}/
   *     {@code -static}/{@code -hide-all-packages}/{@code -prof}
   *     shapes, joined {@code -D}/{@code -U}/{@code -I}/{@code -i}
   *     spellings and lone {@code -I}/{@code -i}/{@code -D}/{@code -U}/
   *     {@code -RTS}, {@code -v<n>} verbosity, value-taking
   *     {@code -package}/{@code -package-db}/{@code -main-is}/
   *     {@code -with-rtsopts}/{@code -outputdir}/
   *     {@code -odir}/{@code -hidir}/{@code -stubdir}/
   *     {@code -dumpdir}/{@code -fplugin}/{@code -dinline-check}/
   *     {@code -optc}/... pairs (plus {@code =}-joined spellings),
   *     {@code +RTS ... -RTS} brackets, {@code -rtsopts}/
   *     {@code -rtsopts=}, {@code -j}/{@code -j<n>} (normalized to
   *     {@code -j1} except invalid {@code -j0}), {@code -m} machine
   *     flags, and {@code -g}/{@code -g<n>}; never null
   *     (an empty list keeps the argv byte-identical to the plain form)
   * @param extraSourceSpellings additional frontend target operands in
   *     typed order (entry excluded): redundant same-file spellings, so
   *     GHC itself reports the duplicate, plus additional bare-top roots
   *     in {@code ghc --make} mode, so GHC builds the upstream union;
   *     never null (empty for the single-source case, which keeps the
   *     argv byte-identical to the plain form)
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
      boolean verbosityExplicit,
      java.util.List<String> extraFrontendArgs,
      java.util.List<String> extraSourceSpellings) {
    /**
     * Note [Frontend verbosity defaults to the {@code ghc} binary].
     *
     * <p>The frontend runs the pinned GHC, whose own default is verbosity
     * 1 with per-mode progress ({@code [i of n] Compiling} for
     * multi-module {@code --make}-style builds, silence for single-module
     * {@code -c}-style compiles; the frontend's quiet-unless-multi
     * messager keeps that contract). The driver therefore injects {@code
     * -v0} only when the caller explicitly silenced verbosity ({@code
     * -v0} last-wins); an unset verbosity flag leaves the frontend at
     * its {@code ghc}-binary default so testsuite goldens carrying
     * upstream {@code --make} progress keep matching. {@code verbose}
     * stays the driver-chatter flag (explicit {@code -v} only).
     */
    public boolean frontendVerbose() {
      return verbose || !verbosityExplicit;
    }
    /**
     * Compatibility 11-argument overload with empty {@code
     * extraSourceSpellings} and an explicitly-settled verbosity (direct
     * programmatic construction keeps the historical quiet default;
     * only the CLI default path leaves verbosity unset).
     */
    public Request(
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
      this(sourceSpelling, invocationCwd, output, opt, timeout, timings, prune,
          frontendCotune, compileOnly, verbose, true, extraFrontendArgs,
          java.util.List.of());
    }
    public Request {
      Objects.requireNonNull(sourceSpelling, "sourceSpelling");
      Objects.requireNonNull(invocationCwd, "invocationCwd");
      Objects.requireNonNull(output, "output");
      Objects.requireNonNull(opt, "opt");
      Objects.requireNonNull(timeout, "timeout");
      extraFrontendArgs = extraFrontendArgs == null
          ? java.util.List.of() : java.util.List.copyOf(extraFrontendArgs);
      extraSourceSpellings = extraSourceSpellings == null
          ? java.util.List.of() : java.util.List.copyOf(extraSourceSpellings);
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
    // Optional testsuite library closure (see Note [Extra closure env
    // wiring]): resolve and validate before any stage runs, so a half
    // configuration or a missing document directory/archive refuses
    // fail-closed here instead of surfacing later as an unattributed
    // "not in the program" link refusal.
    java.util.Optional<ExtraClosure> closure;
    try {
      closure = resolveExtraClosure();
    } catch (IllegalStateException e) {
      return new Result(Status.REFUSED, null, null, e.getMessage(), Map.of(), 3);
    }
    String prevClosureDocs = System.getProperty(EXTRA_CLOSURE_DOCS_PROP);
    String prevClosureJar = System.getProperty(EXTRA_CLOSURE_JAR_PROP);
    try {
      if (closure.isPresent()) {
        System.setProperty(EXTRA_CLOSURE_DOCS_PROP,
            closure.get().docsDir().toString());
        System.setProperty(EXTRA_CLOSURE_JAR_PROP, closure.get().jar().toString());
      }
      Result result = DriverPipeline.run(request);
      // See Note [Multi-module Linking progress] in {@code Main}: the
      // frontend runs {@code -no-link}, so its verbatim Compiling lines
      // never include the stock final Linking step; a published
      // multi-module link build appends it here, after the artifact.
      int moduleCount = localRequestModuleCount(request);
      if (shouldEmitLinkingProgress(request.frontendVerbose(), request.compileOnly(),
          result.status() == Status.OK && result.output() != null, moduleCount)) {
        System.err.println(Main.linkingProgressLine(
            moduleCount, linkingOutputSpelling(request)));
      }
      return result;
    } finally {
      restoreProperty(EXTRA_CLOSURE_DOCS_PROP, prevClosureDocs);
      restoreProperty(EXTRA_CLOSURE_JAR_PROP, prevClosureJar);
    }
  }

  /*
   * Note [Extra closure env wiring]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * ``scripts/pixel.sh`` exports ``GHC_JVM_EXTRA_CLOSURE_DOCS_DIR``
   * (the ``.build/testsuite-closure`` documents) and
   * ``GHC_JVM_EXTRA_CLOSURE_JAR`` (the prebuilt ``closure-archive.jar``)
   * on jar lanes. The native driver (``native-hs/driver/SourceToJar.hs``)
   * has always honoured them -- documents ride as ``--ref-doc`` and the
   * archive merges as a further ``--program`` at assembly -- but this
   * Java driver (and therefore the resident worker, which only ever
   * calls {@link #run}) never read either variable, so every program
   * referencing a closure-only binding (``System.Mem.performGC``,
   * ``GHC.Internal.Control.Monad.unless``, ``Data.Map`` in tcrun021,
   * ...) refused with ``... is not in the program`` on the Java lane
   * while the identical cold native compile succeeded.
   *
   * <p>This slice wires the env contract into the Java driver at the
   * facade, mirroring the ``ghcjvm.pkgCasDir`` property pattern:
   * resolution reads the system property first (the resident worker
   * applies per-request values there, see
   * ``driver.ResidentSourceWorker``), then the environment; a present
   * but blank property is an explicit opt-out that blocks the
   * environment fallback, so a per-request ``env`` object can never
   * leak a previous request's closure into a later compile. The
   * validated binding is published back through the same properties
   * for the duration of one compile (snapshot/restored in
   * {@link #compile} and {@link #run}). Validation mirrors
   * ``SourceToJar.resolveExtraClosure``: both variables or neither,
   * an existing directory and archive, and no closure document
   * duplicating a boot module; every refusal names the offending
   * variable.
   *
   * <p><b>Consumed by the pipeline (w273).</b> Publishing is not
   * linking, so ``driver.DriverPipeline`` itself consumes
   * {@link #resolveExtraClosure()}: ``compileToolArgv`` appends the
   * closure documents as ``--ref-doc`` after the caller's reference
   * documents on both lanes (compile-only boot snapshot and link-lane
   * ``linkRefDocs``), and ``assembleToolArgv`` appends the closure jar
   * as a further ``--program`` after the bound boot archive in
   * ``bootPrograms`` -- exactly as the bound boot archive is treated.
   * The pipeline resolves once after resource discovery (fail-closed
   * refusal before any stage) and bypasses the program cache while a
   * closure is present, since the cache key excludes closure documents.
   * See Note [Extra closure consumption] in ``DriverPipeline``. The
   * adapter's w271 cold fallback for closure-backed ``-package``
   * compiles is retained as an independent route, not a requirement.
   *
   * <p>Resolution is cached single-entry keyed on the raw
   * ``(docs, jar)`` pair (length-prefixed, never newline-joined): the
   * directory listing is re-read on every hit (a changed, unset, or
   * replaced binding therefore never serves stale documents), and a
   * hit revalidates the archive's existence and boot-disjointness
   * exactly as a cold resolve does (w275) -- the cache memoizes the
   * resolved value, never the refusal verdicts. Unset on both sides
   * is the legacy behaviour, byte-identical.
   */
  /** Env var naming the optional extra library-closure document directory. */
  public static final String EXTRA_CLOSURE_DOCS_DIR_ENV = "GHC_JVM_EXTRA_CLOSURE_DOCS_DIR";

  /** Env var naming the optional prebuilt closure archive JAR. */
  public static final String EXTRA_CLOSURE_JAR_ENV = "GHC_JVM_EXTRA_CLOSURE_JAR";

  /** Property publishing the resolved closure document directory for one compile. */
  public static final String EXTRA_CLOSURE_DOCS_PROP = "ghcjvm.extraClosureDocsDir";

  /** Property publishing the resolved closure archive JAR for one compile. */
  public static final String EXTRA_CLOSURE_JAR_PROP = "ghcjvm.extraClosureJar";

  /**
   * A validated optional library closure: the sorted closure documents
   * (they ride as ``--ref-doc``), their directory, and the prebuilt
   * archive packaging them (merged as a further ``--program``).
   */
  public record ExtraClosure(java.util.List<Path> docs, Path docsDir, Path jar) {
    public ExtraClosure {
      docs = docs == null ? java.util.List.of() : java.util.List.copyOf(docs);
      Objects.requireNonNull(docsDir, "docsDir");
      Objects.requireNonNull(jar, "jar");
    }
  }

  /** Single-entry resolution cache key (see Note [Extra closure env wiring]). */
  private static volatile String cachedClosureKey;
  private static volatile ExtraClosure cachedClosure;

  /**
   * Resolves the optional library closure from the ambient bindings:
   * the {@link #EXTRA_CLOSURE_DOCS_PROP} / {@link #EXTRA_CLOSURE_JAR_PROP}
   * properties win over {@link #EXTRA_CLOSURE_DOCS_DIR_ENV} /
   * {@link #EXTRA_CLOSURE_JAR_ENV} (a present-but-blank property is an
   * explicit opt-out). Empty when unconfigured on both sides.
   *
   * @throws IllegalStateException on a half configuration, a missing
   *     directory or archive, or a boot-module conflict
   */
  public static java.util.Optional<ExtraClosure> resolveExtraClosure() {
    String docsProp = System.getProperty(EXTRA_CLOSURE_DOCS_PROP);
    String jarProp = System.getProperty(EXTRA_CLOSURE_JAR_PROP);
    String docsRaw = docsProp != null ? docsProp : System.getenv(EXTRA_CLOSURE_DOCS_DIR_ENV);
    String jarRaw = jarProp != null ? jarProp : System.getenv(EXTRA_CLOSURE_JAR_ENV);
    return resolveExtraClosure(docsRaw, jarRaw);
  }

  /**
   * Resolves the optional library closure from explicit raw spellings
   * (the pure seam behind {@link #resolveExtraClosure()}). Blank on
   * both sides is the legacy opt-out; exactly one side set refuses.
   */
  public static java.util.Optional<ExtraClosure> resolveExtraClosure(String docsRaw, String jarRaw) {
    String dir = docsRaw == null ? "" : docsRaw.strip();
    String jar = jarRaw == null ? "" : jarRaw.strip();
    if (dir.isEmpty() && jar.isEmpty()) {
      cachedClosureKey = null;
      cachedClosure = null;
      return java.util.Optional.empty();
    }
    if (dir.isEmpty()) {
      throw new IllegalStateException("optional library closure archive " + jar
          + " from " + EXTRA_CLOSURE_JAR_ENV + " has no document directory; refusing (set "
          + EXTRA_CLOSURE_DOCS_DIR_ENV + " alongside it)");
    }
    if (jar.isEmpty()) {
      throw new IllegalStateException("optional library closure documents " + dir
          + " from " + EXTRA_CLOSURE_DOCS_DIR_ENV + " have no prebuilt archive; refusing (set "
          + EXTRA_CLOSURE_JAR_ENV + " alongside it)");
    }
    Path docsPath = Path.of(dir);
    if (!java.nio.file.Files.isDirectory(docsPath)) {
      throw new IllegalStateException("optional library closure docs dir " + dir
          + " from " + EXTRA_CLOSURE_DOCS_DIR_ENV + " is missing or not a directory; refusing");
    }
    java.util.List<Path> docs = listClosureDocs(docsPath);
    // Length-prefixed key (see Note [Extra closure env wiring]): a
    // newline-joined pair aliases distinct (dir, jar) spellings.
    String key = dir.length() + ":" + dir + jar.length() + ":" + jar;
    Path jarPath = Path.of(jar);
    ExtraClosure hit = cachedClosure;
    if (hit != null && key.equals(cachedClosureKey) && hit.docs().equals(docs)) {
      // A warm hit revalidates exactly what a cold resolve refuses on
      // (w275): the archive must still be a regular file and the
      // documents must still be boot-disjoint, or a resident JVM would
      // serve a closure a deletion or boot-snapshot swap invalidated.
      if (!java.nio.file.Files.isRegularFile(jarPath)) {
        throw new IllegalStateException("optional library closure jar " + jar
            + " from " + EXTRA_CLOSURE_JAR_ENV + " is missing; refusing");
      }
      refuseBootClash(docs);
      return java.util.Optional.of(hit);
    }
    if (!java.nio.file.Files.isRegularFile(jarPath)) {
      throw new IllegalStateException("optional library closure jar " + jar
          + " from " + EXTRA_CLOSURE_JAR_ENV + " is missing; refusing");
    }
    refuseBootClash(docs);
    ExtraClosure resolved = new ExtraClosure(docs, docsPath.toAbsolutePath(), jarPath.toAbsolutePath());
    cachedClosureKey = key;
    cachedClosure = resolved;
    return java.util.Optional.of(resolved);
  }

  /** Sorted {@code .jstg.json} documents of one closure directory, read now. */
  private static java.util.List<Path> listClosureDocs(Path docsDir) {
    java.util.List<Path> docs = new java.util.ArrayList<>();
    try (var entries = java.nio.file.Files.list(docsDir)) {
      for (Path entry : entries.toList()) {
        if (entry.getFileName().toString().endsWith(".jstg.json")) {
          docs.add(entry.toAbsolutePath());
        }
      }
    } catch (java.io.IOException e) {
      throw new IllegalStateException("optional library closure docs dir " + docsDir
          + " cannot be listed (" + e.getMessage() + "); refusing");
    }
    docs.sort(null);
    return java.util.List.copyOf(docs);
  }

  /**
   * Refuses any closure document whose module spellings (the full stem
   * plus the <unit>_ remainder, mirroring ``SourceToJar``) name a boot
   * module: closure documents must never override boot units. The
   * check reads the installed snapshot when discovery is available;
   * without an install tree the pipeline's own discovery fails closed
   * before any stage runs, so skipping here never admits a clash.
   */
  private static void refuseBootClash(java.util.List<Path> docs) {
    java.util.Set<String> bootModules;
    try {
      var resources = ghcjvm.compiler.driver.Resources.discover();
      bootModules = new java.util.HashSet<>();
      for (var bootDoc : resources.bootDocs()) {
        bootModules.addAll(closureDocModules(bootDoc.path()));
      }
    } catch (Exception e) {
      return;
    }
    for (Path doc : docs) {
      for (String module : closureDocModules(doc)) {
        if (bootModules.contains(module)) {
          throw new IllegalStateException("optional library closure document " + doc
              + " duplicates a boot module; refusing to override boot units");
        }
      }
    }
  }

  /** Module spellings of one closure/boot document filename (see Note [Extra closure env wiring]). */
  private static java.util.List<String> closureDocModules(Path path) {
    String base = path.getFileName().toString();
    String stem = base.endsWith(".jstg.json")
        ? base.substring(0, base.length() - ".jstg.json".length()) : base;
    int underscore = stem.indexOf('_');
    return underscore >= 0
        ? java.util.List.of(stem, stem.substring(underscore + 1))
        : java.util.List.of(stem);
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
   * root cause 1, extended by WO-STDERR-FRONTEND-GAP): standalone shapes
   * the pinned frontend (real GHC) validates loudly. {@code -v<n>}
   * verbosity is handled separately above; output-dir and package shapes
   * live in {@link #FRONTEND_VALUE_FLAGS}. {@code -prof} rides verbatim:
   * profiling/HPC only add {@code StgTick} cost-centre annotations that the
   * JSTG pipeline carries transparently (see Note [Profiling ticks are
   * backend-transparent] in {@code frontend/app/Main.hs}), so the frontend
   * accepts them exactly as GHC does.
   */
  public static final java.util.Set<String> FRONTEND_BOOL_FLAGS = java.util.Set.of(
      "-w", "-cpp", "-haddock", "-no-haddock", "-no-hs-main",
      "-static", "-hide-all-packages", "-prof",
      "-no-user-package-db", "-fhpc", "-threaded", "-no-keep-hi-files",
      "-keep-o-files", "-no-keep-o-files", "-single-threaded",
      // W272: further GHC-valid booleans the pinned frontend accepts
      // (verified against stock ghc 9.14 --show-options spellings);
      // driver-refusing them bannered should_fail rows whose goldens
      // carry the frontend's own diagnostics instead.
      "-keep-hi-files", "-user-package-db", "-no-global-package-db",
      "-clear-package-db", "-hide-all-plugin-packages",
      // W285: -distrust-all-packages exact-match only: without it the
      // joined-prefix lane splits it at -distrust (stock GHC 9.14
      // lists it as its own NoArg flag, verified -c rc 0 silent).
      "-trust-all-packages", "-distrust-all-packages", "-rdynamic", "-no-link", "-shared",
      "-staticlib", "-split-sections", "-ticky",
      "-eventlog", "-syslib", "-no-user-package-conf",
      "-include-cpp-deps", "-include-pkg-deps", "-dep-makefile",
      // W273: remaining GHC 9.14 --show-options booleans (each verified
      // against stock ghc -c): keep-*-file(s) singular/plural pairs,
      // deprecated -recomp/-auto/-caf-all spellings, ticky sub-flags,
      // and dynlib/link bools. (-pie/-no-pie and -pgm*-supports-no-pie
      // stay bannered: the profiling gate owns -p* tokens downstream.)
      "-keep-hc-file", "-keep-hc-files", "-keep-hi-file",
      "-keep-hscpp-file", "-keep-hscpp-files", "-keep-llvm-file",
      "-keep-llvm-files", "-keep-o-file", "-keep-s-file", "-keep-s-files",
      "-keep-tmp-files", "-no-keep-hi-file", "-no-keep-o-file",
      "-recomp", "-no-recomp", "-ticky-allocd", "-ticky-ap-thunk",
      "-ticky-dyn-thunk", "-ticky-LNE", "-ticky-tag-checks",
      "-no-auto-link-packages", "-no-rtsopts", "-no-rtsopts-suggestions",
      "-auto", "-auto-all", "-caf-all", "-no-auto", "-no-auto-all",
      "-no-caf-all", "-#include", "-Rghc-timing",
      "-relative-dynlib-paths", "-copy-libs-when-linking",
      // W274: diagnostic-rendering booleans (stock ghc 9.14
      // --show-options, verified -c): -Werror promotes warnings to
      // errors, -fshow-warning-groups annotates "(in -Wall)",
      // -fno-diagnostics-show-caret drops caret blocks, and
      // -Wwarnings-deprecations enables the deprecations group.
      // Exact-match here guarantees byte-identical frontend stderr;
      // bare -Wno-error is not a GHC flag and stays frontend-refused.
      "-Werror", "-Wwarnings-deprecations", "-Wno-warnings-deprecations",
      "-fshow-warning-groups", "-fno-show-warning-groups",
      "-fdiagnostics-show-caret", "-fno-diagnostics-show-caret",
      // W276: should_fail typechecker/pattern diagnostics (stock ghc
      // 9.14 --show-options, verified -c): -fdefer-*-type-errors turn
      // errors into deferred warnings (rc 0, promoted back to rc 1
      // only by -Werror/-Werror=deferred-type-errors), -Wmissing-
      // signatures and -Wincomplete-patterns/-record-updates/-uni-
      // patterns warn (rc 0) until -Werror promotes them. Exact-match
      // here keeps frontend stderr/rc byte-identical to stock GHC.
      "-fdefer-type-errors", "-fno-defer-type-errors", "-fdefer-typed-holes",
      "-fno-defer-typed-holes", "-fdefer-out-of-scope-variables",
      "-fno-defer-out-of-scope-variables", "-fdefer-diagnostics",
      "-fno-defer-diagnostics", "-Wmissing-signatures", "-Wno-missing-signatures",
      "-Wmissing-local-signatures", "-Wmissing-exported-signatures",
      "-Wdeferred-type-errors", "-Wno-deferred-type-errors",
      "-Wdeferred-out-of-scope-variables", "-Wno-deferred-out-of-scope-variables",
      "-Wincomplete-patterns", "-Wno-incomplete-patterns",
      "-Wincomplete-record-updates", "-Wno-incomplete-record-updates",
      "-Wincomplete-uni-patterns", "-Wno-incomplete-uni-patterns",
      "-Werror=missing-signatures", "-Wno-error=missing-signatures",
      "-Werror=deferred-type-errors", "-Wno-error=deferred-type-errors",
      "-Werror=incomplete-patterns", "-Wno-error=incomplete-patterns",
      "-Werror=incomplete-record-updates", "-Werror=incomplete-uni-patterns",
      "-Wwarn=missing-signatures", "-Wwarn=deferred-type-errors",
      // W277: compat/unused-packages/category/TH spellings (stock ghc
      // 9.14 --show-options, verified -c): -Wcompat (and its
      // payloads) gates the compat group, -Wunused-packages warns on
      // -package units the compilation never needed, the
      // deprecations/extended-warnings categories promote via
      // -Werror=<category> (WarningCategory6 shape), and the
      // TemplateHaskell/ExplicitForAll/-fenable-th-splice-warnings
      // flags wire TH splices to the frontend's own diagnostics.
      // Exact-match here keeps frontend stderr/rc byte-identical.
      "-Wcompat", "-Wno-compat", "-Wcompat-unqualified-imports",
      "-Wno-compat-unqualified-imports", "-Werror=compat", "-Wno-error=compat",
      "-Wwarn=compat", "-Wunused-packages", "-Wno-unused-packages",
      "-Werror=unused-packages", "-Wno-error=unused-packages",
      "-Wwarn=unused-packages", "-Wdeprecations", "-Wno-deprecations",
      "-Werror=warnings-deprecations", "-Wno-error=warnings-deprecations",
      "-Wwarn=warnings-deprecations", "-Wextended-warnings",
      "-Wno-extended-warnings", "-Werror=extended-warnings",
      "-Wno-error=extended-warnings", "-Wwarn=extended-warnings",
      "-XTemplateHaskell", "-XNoTemplateHaskell", "-XExplicitForAll",
      "-XNoExplicitForAll", "-XTemplateHaskellQuotes", "-XNoTemplateHaskellQuotes",
      "-fenable-th-splice-warnings", "-fno-enable-th-splice-warnings",
      // W280: remaining should_fail diagnostic families (stock ghc
      // 9.14 verified -c): the deprecations *category* promotes via
      // -Werror=deprecations (WarningCategory6 shape, distinct from
      // the warnings-deprecations group), deprecated-flags/pragmas
      // groups (incl. -Werror=compat-unqualified-imports, whose
      // deprecation warning -Werror=deprecated-flags promotes),
      // missing-local/exported-signatures completions (plain
      // negations and -Werror=/-Wno-error=/-Wwarn= payloads),
      // incomplete-pattern completions, deferred-out-of-scope
      // payloads, -Werror=all/-Wwarn=all/-Wwarn, typed-holes group
      // (TH hole diagnostics deferred by -fdefer-typed-holes,
      // promoted by -Werror=typed-holes), -ferror-spans (TH splice
      // span rendering), and operator-whitespace (TH `$` whitespace
      // diagnostics). Exact-match here keeps frontend stderr/rc
      // byte-identical; -Wno-warn=* stays off this lane (stock GHC
      // answers it with its own unrecognised-warning-flag warning).
      "-Werror=deprecations", "-Wno-error=deprecations", "-Wwarn=deprecations",
      "-Wdeprecated-flags", "-Wno-deprecated-flags", "-Werror=deprecated-flags",
      "-Wno-error=deprecated-flags", "-Wwarn=deprecated-flags",
      "-Wdeprecated-pragmas", "-Wno-deprecated-pragmas", "-Werror=deprecated-pragmas",
      "-Wno-error=deprecated-pragmas", "-Wwarn=deprecated-pragmas",
      "-Werror=compat-unqualified-imports", "-Wno-error=compat-unqualified-imports",
      "-Wwarn=compat-unqualified-imports",
      "-Wno-missing-local-signatures", "-Wno-missing-exported-signatures",
      "-Werror=missing-local-signatures", "-Wno-error=missing-local-signatures",
      "-Wwarn=missing-local-signatures", "-Werror=missing-exported-signatures",
      "-Wno-error=missing-exported-signatures", "-Wwarn=missing-exported-signatures",
      "-Wno-error=incomplete-record-updates", "-Wno-error=incomplete-uni-patterns",
      "-Wwarn=incomplete-patterns", "-Wwarn=incomplete-record-updates",
      "-Wwarn=incomplete-uni-patterns",
      "-Werror=deferred-out-of-scope-variables", "-Wno-error=deferred-out-of-scope-variables",
      "-Wwarn=deferred-out-of-scope-variables",
      "-Werror=all", "-Wno-error=all", "-Wwarn=all", "-Wwarn",
      "-Wtyped-holes", "-Wno-typed-holes", "-Werror=typed-holes",
      "-Wno-error=typed-holes", "-Wwarn=typed-holes",
      "-ferror-spans", "-fno-error-spans",
      "-Woperator-whitespace", "-Wno-operator-whitespace", "-Werror=operator-whitespace",
      "-Wno-error=operator-whitespace", "-Wwarn=operator-whitespace",
      "-Woperator-whitespace-ext-conflict", "-Wno-operator-whitespace-ext-conflict",
      "-Werror=operator-whitespace-ext-conflict", "-Wno-error=operator-whitespace-ext-conflict",
      "-Wwarn=operator-whitespace-ext-conflict",
      // W281: default/everything supergroups (stock ghc 9.14
      // --show-options, verified -c): -Wdefault is the standardWarnings
      // group WCompatDefault proves disjoint from -Wcompat, and
      // -Weverything is its supergroup sibling (cf. -Werror=all above).
      // Last cluster families on the exact-match lane; near-misses such
      // as -Wcompat-default stay off it (stock GHC answers those with
      // its own unrecognised-warning-flag warning).
      "-Wdefault", "-Wno-default", "-Werror=default", "-Wno-error=default",
      "-Wwarn=default", "-Weverything", "-Wno-everything",
      "-Werror=everything", "-Wno-error=everything", "-Wwarn=everything");

  /**
   * Value-taking GHC flags forwarded verbatim with their value
   * (WO-COMPILE-TRIAGE root cause 2, extended by
   * WO-STDERR-FRONTEND-GAP): the value token is consumed with the
   * flag, literally like GHC, so a directory or package name is never
   * misread as the source file. A trailing flag with no following
   * token rides lone: GHC itself reports the missing argument loudly
   * ({@code ghc: on the commandline: missing argument for flag}),
   * so the driver never invents its own wording for a condition GHC defines.
   * The driver's own owned {@code -outputdir} follows them in the
   * frontend argv, so artifacts stay confined. {@code -optc}/
   * {@code -optP}/... (length &gt; 4) are handled alongside these by
   * prefix rule in {@link #run}.
   *
   * <p>{@code -I} and {@code -i} are deliberately absent: in GHC's
   * flag table {@code -I} is {@code Prefix} (a bare {@code -I} is a
   * missing-argument error and never consumes the next token) and
   * {@code -i} is {@code OptPrefix} (a bare {@code -i} adds an empty
   * path and never consumes either). Both live in
   * {@link #FRONTEND_LONE_FLAGS}. Exact-value matching runs before
   * the joined {@code -D}/{@code -U}/{@code -I}/{@code -i} prefix
   * rule: {@code -ignore-package} and {@code -instantiated-with} start
   * with {@code -i} and must pair with their value, never ride as a
   * joined include path while their value leaks into the sources.
   */
  public static final java.util.Set<String> FRONTEND_VALUE_FLAGS = java.util.Set.of(
      "-package", "-package-id", "-package-db", "-package-env", "-hide-package", "-trust", "-distrust",
      "-ignore-package", "-instantiated-with", "-main-is", "-this-unit-id", "-unit-id", "-unit",
      "-working-dir", "-with-rtsopts",
      "-outputdir", "-odir", "-hidir", "-stubdir", "-dumpdir",
      "-hiedir", "-hpcdir", "-tmpdir",
      "-ohi", "-osuf", "-odsuf", "-hisuf", "-hcsuf", "-hiesuf",
      "-fplugin", "-fplugin-opt", "-fplugin-library", "-ffrontend-opt",
      "-dinline-check", "-drule-check", "-dppr-cols", "-pgmL",
      // W272: further GHC-valid value flags (stock ghc 9.14). Exact
      // matching runs before the -d/-f/-W/-i prefix lanes, so values
      // are never leaked as bogus source operands (the -dep-suffix
      // usage-dump shape) and the source spelling survives intact.
      "-package-conf", "-package-name", "-this-package-name",
      "-plugin-package", "-plugin-package-id", "-base-unit-id",
      "-hidden-module", "-reexported-module", "-exclude-module",
      "-dep-suffix", "-this-component-id", "-F", "-n",
      // Bare -pgm* program flags: VALUE-shape consumption also makes
      // the profiling gate skip flag+value (it honours this set), so
      // -pgmc gcc never reads as a bad -p spelling. Joined -pgmcgcc
      // and -pie/-no-pie stay on the GHC banner lane: the profiling
      // gate would misread them as profiling options downstream.
      "-pgmlo", "-pgmlc", "-pgmlas", "-pgmlm", "-pgmi", "-pgmP",
      "-pgmJSP", "-pgmCmmP", "-pgmF", "-pgmc", "-pgmcxx", "-pgms",
      "-pgma", "-pgml", "-pgmwindres", "-pgmar", "-pgmotool",
      "-pgminstall_name_tool", "-pgmranlib",
      // W273: -haddock-opts (HasArg) and bare -l (consumes its library
      // name as a separate token, verified against stock ghc -c);
      // joined -l<lib>/-L<dir> ride whole in the prefix rule below.
      // W282: -x <extension> (stock GHC: separate value only, governing
      // following operands; joined -xhs/-x=hs stay bannered downstream).
      "-haddock-opts", "-l", "-x");

  // Joined Prefix package spellings are classified by
  // UnitPaths.prefixFlag (stock GHC 9.14 verified; -unit forms absent).

  /**
   * Standalone single-dash shapes GHC accepts without a separate value
   * token (WO-STDERR-FRONTEND-GAP); they ride verbatim.
   * {@code -I}/{@code -i} are the GHC {@code Prefix}/{@code OptPrefix}
   * include/import shapes (never consume); {@code -D}/{@code -U} are
   * {@code AnySuffix} (a bare one reaches the C preprocessor as is);
   * a lone {@code -RTS} closes no bracket and GHC accepts it.
   */
  public static final java.util.Set<String> FRONTEND_LONE_FLAGS = java.util.Set.of(
      "-I", "-i", "-D", "-U", "-RTS", "-L");

  /**
   * Bare {@code -opt*} prefixes (the {@code ghc --show-options} table):
   * only these exact tokens consume a separate value token; longer
   * joined tokens ride whole (see the {@code -opt} rule in {@link #run}).
   */
  private static final java.util.Set<String> FRONTEND_OPT_BARE_PREFIXES =
      NativeAssets.BARE_OPT_PREFIXES;


  /**
   * Resolve whether the frontend receives the co-tuning passes. An
   * explicit CLI choice wins; otherwise the environment ({@code =1}
   * enables, {@code =0} disables); otherwise the opt level decides:
   * co-tuning is on by default at {@code -O1} and {@code -O2}, never
   * at {@code -O0}.
   */
  // See Note [Pragma-leveled modules opt out of additive frontend tuning].
  static boolean resolveFrontendCotune(Boolean explicit, String opt) {
    return resolveFrontendCotune(explicit, opt, false);
  }

  /**
   * Pragma-aware co-tuning resolution. A module-level explicit
   * {@code -O} pragma only settles the default: an explicit CLI choice
   * or environment override still wins.
   */
  // See Note [Pragma-leveled modules opt out of additive frontend tuning].
  static boolean resolveFrontendCotune(
      Boolean explicit, String opt, boolean pragmaSetsLevel) {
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
    if (pragmaSetsLevel) {
      return false;
    }
    return !"-O0".equals(opt);
  }

  /*
   * Note [Pragma-leveled modules opt out of additive frontend tuning]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The co-tuning passes ({@link #FRONTEND_COTUNE_FLAGS}, plus the
   * {@code -O2} unfolding flags in {@code driver.SourceCompile}) are
   * command-line-explicit {@code -f} flags the oracle run never passes.
   * GHC gives explicit {@code -f} flags precedence independent of the
   * {@code -O} level: they stay in force even when a module downgrades
   * via its own {@code {-# OPTIONS_GHC -O0 #-}} pragma, so the
   * simplifier runs a hybrid configuration the oracle never uses.
   * Live testsuite-pixel evidence: oracle-compared simplifier dumps for
   * pragma-leveled modules record pure level output while the co-tuned
   * frontend emits extra strictness signatures and specializations for
   * the same effective level. When any request source carries an
   * explicit {@code -O} level pragma, the driver therefore withholds
   * the additive flags for the whole request, restoring exact flag
   * parity with the oracle (same command line minus the additive set,
   * same effective per-module levels). Explicit operator intent ({@code
   * --frontend-cotune}, {@code --no-frontend-cotune}, {@code
   * GHC_JVM_FRONTEND_COTUNE}) always wins; the pragma only settles the
   * default. The scan is line-lexical over each request source's head
   * ({@link #OPT_PRAGMA_SCAN_LIMIT} bytes; pragmas live in the module
   * header), tracks {@code {- -}} nesting so commented pragmas never
   * count, and fails open (unreadable files, multi-line pragmas, and
   * malformed spellings keep today's default; the frontend remains the
   * loud validator of the actual flags).
   */

  /** Head bytes scanned per source for an explicit level pragma (see Note [Pragma-leveled modules opt out of additive frontend tuning]). */
  static final int OPT_PRAGMA_SCAN_LIMIT = 64 * 1024;

  /**
   * True when any of the given sources carries a single-line {@code
   * {-# OPTIONS_GHC ... #-}} pragma setting an explicit {@code -O}
   * level ({@code -O0}, {@code -Onot}, {@code -O}, {@code -O1}, {@code
   * -O2}, or {@code -O<n>} digits). See Note [Pragma-leveled modules
   * opt out of additive frontend tuning].
   */
  static boolean hasExplicitOptLevelPragma(java.util.List<Path> sources) {
    if (sources == null) {
      return false;
    }
    for (Path source : sources) {
      if (source != null && carriesOptLevelPragma(source)) {
        return true;
      }
    }
    return false;
  }

  /** Bounded single-file leg of {@link #hasExplicitOptLevelPragma}. */
  private static boolean carriesOptLevelPragma(Path source) {
    byte[] buffer = new byte[OPT_PRAGMA_SCAN_LIMIT];
    int total = 0;
    try (java.io.InputStream in = java.nio.file.Files.newInputStream(source)) {
      int read;
      while (total < buffer.length
          && (read = in.read(buffer, total, buffer.length - total)) != -1) {
        total += read;
      }
    } catch (java.io.IOException | SecurityException e) {
      return false;
    }
    String text =
        new String(buffer, 0, total, java.nio.charset.StandardCharsets.UTF_8);
    int depth = 0;
    int start = 0;
    while (start < text.length()) {
      int end = text.indexOf('\n', start);
      if (end < 0) {
        end = text.length();
      }
      String line = text.substring(start, end);
      if (isOptLevelPragmaLine(line, depth)) {
        return true;
      }
      depth = blockDepthAfter(line, depth);
      start = end + 1;
    }
    return false;
  }

  /**
   * True when {@code line} opens an explicit level pragma outside any
   * {@code {- -}} block comment and outside any {@code --} line
   * comment. A pragma whose opener sits inside a line comment is
   * documentation, never a flag.
   */
  private static boolean isOptLevelPragmaLine(String line, int depth) {
    int pragma = line.indexOf("{-#");
    while (pragma >= 0) {
      int comment = line.indexOf("--");
      if (comment >= 0 && comment < pragma) {
        return false;
      }
      // A block opened earlier on this same line also hides the pragma:
      // only a pragma at nesting zero (incoming depth plus this line's
      // own prefix) counts.
      if (depth == 0
          && blockDepthAfter(line.substring(0, pragma), depth) == depth
          && isOptionsPragmaAt(line, pragma)) {
        return true;
      }
      pragma = line.indexOf("{-#", pragma + 3);
    }
    return false;
  }

  /** True when {@code {-#} at {@code pragma} opens an {@code OPTIONS_GHC} pragma. */
  private static boolean isOptionsPragmaAt(String line, int pragma) {
    int name = pragma + 3;
    while (name < line.length()
        && (line.charAt(name) == ' ' || line.charAt(name) == '\t')) {
      name++;
    }
    String keyword = "OPTIONS_GHC";
    if (!line.startsWith(keyword, name)) {
      return false;
    }
    int after = name + keyword.length();
    if (after >= line.length()
        || (line.charAt(after) != ' ' && line.charAt(after) != '\t')) {
      return false;
    }
    int close = line.indexOf("#-}", after);
    if (close < 0) {
      return false;
    }
    return containsOptLevel(line.substring(after, close));
  }

  /** True when a whitespace-separated token sets an explicit {@code -O} level. */
  private static boolean containsOptLevel(String flags) {
    int token = 0;
    while (token < flags.length()) {
      while (token < flags.length()
          && (flags.charAt(token) == ' ' || flags.charAt(token) == '\t')) {
        token++;
      }
      int end = token;
      while (end < flags.length()
          && flags.charAt(end) != ' ' && flags.charAt(end) != '\t') {
        end++;
      }
      if (end > token && isOptLevelToken(flags.substring(token, end))) {
        return true;
      }
      token = end;
    }
    return false;
  }

  /**
   * Exact level spellings only: {@code -O0}, {@code -Onot}, {@code -O},
   * {@code -O1}, {@code -O2}, and {@code -O<n>} digits. Anything else
   * starting with {@code -O} ({@code -Ofoo}, {@code -Optics}, ...) is
   * not a level and never withholds tuning.
   */
  private static boolean isOptLevelToken(String token) {
    if (token.equals("-O0")
        || token.equals("-Onot")
        || token.equals("-O")
        || token.equals("-O1")
        || token.equals("-O2")) {
      return true;
    }
    if (token.length() > 2 && token.startsWith("-O")) {
      for (int k = 2; k < token.length(); k++) {
        if (!Character.isDigit(token.charAt(k))) {
          return false;
        }
      }
      return true;
    }
    return false;
  }

  /**
   * Block-comment nesting after one line. {@code {-} not followed by
   * {@code #} opens (Haskell block comments nest); {@code -}} closes.
   * Line-lexical like the pragma scan itself: string literals spanning
   * these shapes are out of scope (see Note [Pragma-leveled modules opt
   * out of additive frontend tuning]).
   */
  private static int blockDepthAfter(String line, int depth) {
    int k = 0;
    while (k < line.length()) {
      if (line.startsWith("{-", k)
          && (k + 2 >= line.length() || line.charAt(k + 2) != '#')) {
        depth++;
        k += 2;
      } else if (line.startsWith("-}", k)) {
        if (depth > 0) {
          depth--;
        }
        k += 2;
      } else {
        k++;
      }
    }
    return depth;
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
  public static String normalizeOptLevel(String arg) {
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
        // Manual zero-strip: the regex spelling recompiles its pattern
        // on every call, while this loop strips the identical prefix.
        int zeros = 0;
        while (zeros < rest.length() && rest.charAt(zeros) == '0') {
          zeros++;
        }
        String stripped = rest.substring(zeros);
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
   * True for {@code -j<n>} with all-digit {@code n} (GHC {@code
   * OptIntSuffix}); the numeric value itself is parsed at the use
   * site with overflow tolerance (an absurd digit string rides
   * verbatim so the frontend reports GHC's own malformed-integer
   * error, exactly like GHC).
   */
  static boolean isJDigits(String arg) {
    if (!arg.startsWith("-j") || arg.length() <= 2) {
      return false;
    }
    for (int k = 2; k < arg.length(); k++) {
      if (!Character.isDigit(arg.charAt(k))) {
        return false;
      }
    }
    return true;
  }

  /*
   * Note [B3 Compiler Support Perf]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Hot-path allocation discipline for the compiler support lane
   * (FrameBridge / PlanBridge / PlanCollectionBridge / Primops /
   * LocalFunctions / Wave9Region / Main driver helpers /
   * SourceDriver / SelfHostedBootstrapDriver / RefusalHistogram):
   * the spelling suffixes below are shared statics (no per-call
   * string constants or pattern recompiles), and operand probing
   * reuses the one shared suffix table. Resolution results and
   * diagnostics are unchanged.
   */
  /** Haskell suffixes probed by {@link #resolveSourceOperand}, in order. */
  private static final String[] HASKELL_EXTENSIONS = {".hs", ".lhs"};

  /** B3 Compiler Support Perf: shared spelling suffixes (no per-call literals). */
  private static final String HS_SUFFIX = ".hs";
  private static final String LHS_SUFFIX = ".lhs";
  private static final String JAR_SUFFIX = ".jar";

  /**
   * The default output jar stem for one source file name: the trailing
   * {@code .hs} (when present) replaced by {@code .jar}, exactly like
   * the regex spelling but without recompiling a pattern per call. A
   * non-{@code .hs} name (only reachable for bare-top spellings that
   * resolved to a {@code .hs} file) keeps the full name plus {@code
   * .jar}, as before.
   */
  public static String stemJarName(String fileName) {
    if (fileName.endsWith(HS_SUFFIX)) {
      return fileName.substring(0, fileName.length() - HS_SUFFIX.length()) + JAR_SUFFIX;
    }
    if (fileName.endsWith(LHS_SUFFIX)) {
      return fileName.substring(0, fileName.length() - LHS_SUFFIX.length()) + JAR_SUFFIX;
    }
    return fileName + JAR_SUFFIX;
  }

  /**
   * True for {@code -v<n>} with ASCII digits (the {@code matches} regex
   * spelling recompiles its pattern on every argv token; this loop
   * decides the identical shape with no allocation). {@code -v} alone
   * is handled by the caller, never here.
   */
  public static boolean isVerboseLevel(String arg) {
    if (!arg.startsWith("-v") || arg.length() <= 2) {
      return false;
    }
    for (int k = 2; k < arg.length(); k++) {
      char c = arg.charAt(k);
      if (c < '0' || c > '9') {
        return false;
      }
    }
    return true;
  }

  /**
   * Parse one {@code -v} token the way GHC's OptIntSuffix flag does:
   * an optional {@code =}, an optional leading {@code -}, then at
   * least one digit (overflow saturates upwards, never throws).
   * Returns whether verbosity is enabled (positive level; zero and
   * negative levels clamp quiet, like GHC), or {@code null} when the
   * suffix is not an integer at all ({@code -vfoo}, {@code -v=},
   * {@code -version}): the caller reports those with GHC's
   * malformed-integer banner, matching stock exit 1 wording.
   *
   * @param arg a token starting with {@code -v}
   */
  static Boolean verboseEnabled(String arg) {
    if (arg.equals("-v")) {
      return Boolean.TRUE;
    }
    String rest = arg.substring(2);
    if (rest.startsWith("=")) {
      rest = rest.substring(1);
    }
    boolean negative = rest.startsWith("-");
    if (negative) {
      rest = rest.substring(1);
    }
    if (rest.isEmpty()) {
      return null;
    }
    boolean zero = true;
    for (int k = 0; k < rest.length(); k++) {
      char c = rest.charAt(k);
      if (c < '0' || c > '9') {
        return null;
      }
      if (c != '0') {
        zero = false;
      }
    }
    return !negative && !zero;
  }

  /**
   * Resolve one source operand the way GHC guesses targets: the path
   * itself when it names an existing regular file, else the same
   * spelling with a Haskell suffix ({@code Foo} beside {@code Foo.hs}).
   * Returns {@code null} when neither names a file. Only the spelled
   * directory is searched (the driver's {@code -i} covers the source's
   * own directory, like the frontend step); a stem living in another
   * include directory stays a usage refusal, not a guessed file.
   * See Note [Bare multimod tops resolve like GHC targets] in
   * {@code driver.SourceCompile} for the consumers sharing this rule.
   *
   * <p>Resolution throughput: the suffix table is a shared constant,
   * never a per-call array alloc; every probe still re-reads the live
   * filesystem, so a file changed between calls is always observed.
   * See Note [Driver boot publish throughput] in
   * {@code ghcjvm.compiler.driver.Resources}.
   */
  public static Path resolveSourceOperand(Path cwd, String spelling) {
    if (spelling == null || spelling.isEmpty() || spelling.indexOf('\0') >= 0) {
      return null;
    }
    try {
      Path direct = cwd.resolve(spelling);
      if (java.nio.file.Files.isRegularFile(direct)) {
        return direct.toRealPath();
      }
      for (String ext : HASKELL_EXTENSIONS) {
        Path cand = cwd.resolve(spelling + ext);
        if (java.nio.file.Files.isRegularFile(cand)) {
          return cand.toRealPath();
        }
      }
    } catch (java.io.IOException | IllegalArgumentException | SecurityException e) {
      return null;
    }
    return null;
  }

  /*
   * Note [W276 --make import dirs and missing-target banners]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Stock GHC searches a bare target in the invocation directory
   * first, then each `-i<dirs>` root in order (colon-split, `=` form
   * accepted, a lone `-i`/`-i=` clears the accumulated dirs), mapping
   * a dotted module `Foo.Bar` onto `Foo/Bar.hs`. The driver resolved
   * operands in cwd only, so `--make -isrc Top` died exit 2 before
   * the frontend could build it, and a missing `--make` target took
   * the driver's usage banner instead of GHC's exit-1 diagnostics
   * (GHC-82272 / GHC-49196 / invalid-target). Non-`--make` missing
   * operands keep the exit-2 usage lane unchanged.
   */
  /** {@code -i} roots from forwarded frontend args, in GHC search order. */
  private static java.util.List<Path> importDirs(java.util.List<String> args, Path cwd) {
    java.util.List<Path> dirs = new java.util.ArrayList<>();
    for (int k = 0; k < args.size(); k++) {
      String arg = args.get(k);
      if (FRONTEND_VALUE_FLAGS.contains(arg)) {
        k++;
        continue;
      }
      if (FRONTEND_BOOL_FLAGS.contains(arg)) {
        continue;
      }
      if (arg.equals("-i") || arg.equals("-i=")) {
        dirs.clear();
        continue;
      }
      if (arg.startsWith("-i") && arg.length() > 2) {
        String rest = arg.substring(2);
        if (rest.startsWith("=")) {
          rest = rest.substring(1);
        }
        if (rest.isEmpty()) {
          dirs.clear();
          continue;
        }
        for (String elem : rest.split(java.io.File.pathSeparator, -1)) {
          dirs.add(elem.isEmpty() ? cwd : cwd.resolve(elem));
        }
      }
    }
    return dirs;
  }

  /** {@link #resolveSourceOperand} extended through cwd then {@code -i} roots. */
  private static Path resolveWithImportDirs(
      Path cwd, String spelling, java.util.List<Path> dirs) {
    Path direct = resolveSourceOperand(cwd, spelling);
    if (direct != null) {
      return direct;
    }
    String rel = spelling.startsWith("./") ? spelling.substring(2) : spelling;
    boolean suffixed = rel.endsWith(".hs") || rel.endsWith(".lhs");
    String moduleRel = suffixed ? null : rel.replace('.', '/');
    java.util.List<Path> roots = new java.util.ArrayList<>();
    roots.add(cwd);
    roots.addAll(dirs);
    for (Path root : roots) {
      java.util.List<String> candidates = new java.util.ArrayList<>();
      candidates.add(rel);
      if (moduleRel != null && !moduleRel.equals(rel)) {
        candidates.add(moduleRel);
      }
      for (String base : candidates) {
        try {
          Path cand = root.resolve(base);
          if (java.nio.file.Files.isRegularFile(cand)) {
            return cand.toRealPath();
          }
          for (String ext : HASKELL_EXTENSIONS) {
            Path withExt = root.resolve(base + ext);
            if (java.nio.file.Files.isRegularFile(withExt)) {
              return withExt.toRealPath();
            }
          }
        } catch (java.io.IOException | IllegalArgumentException | SecurityException e) {
          return null;
        }
      }
    }
    return null;
  }

  /*
   * Note [Multi-module Linking progress in SourceDriver]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The frontend exports documents with {@code -no-link} at the ghc
   * binary's default verbosity, so a multi-module build's verbatim
   * stderr already carries its {@code [i of n] Compiling} lines but
   * never stock GHC's final {@code [n of n] Linking} step (the pixel
   * {@code T23829_tardy} stderr diff). {@link #compile} appends that
   * one line after a published link-lane build, sized by the local
   * import closure of the request roots ({@link
   * #localModuleClosureCount}): the same transitive local modules the
   * frontend compiled. The count is line-lexical and fail-open like
   * the pragma scan -- an unreadable file is a leaf, an unresolved
   * import (boot/prelude) is not local -- because on the success path
   * the frontend has already validated every reached module; this
   * scan only sizes progress text and never gates the build.
   * Explicit {@code -v0} (frontend silenced) and {@code -c} stay
   * silent, exactly like stock {@code ghc}.
   */
  /** True when a published link build must append the Linking step. */
  public static boolean shouldEmitLinkingProgress(boolean frontendVerbose, boolean compileOnly,
      boolean published, int moduleCount) {
    return frontendVerbose && !compileOnly && published && moduleCount >= 2;
  }

  /** Local modules reached from {@code roots} through {@code dirs}. */
  public static int localModuleClosureCount(Path cwd, java.util.List<Path> roots,
      java.util.List<Path> dirs) {
    Objects.requireNonNull(cwd, "cwd");
    Objects.requireNonNull(roots, "roots");
    Objects.requireNonNull(dirs, "dirs");
    java.util.Set<String> seen = new java.util.HashSet<>();
    java.util.ArrayDeque<Path> work = new java.util.ArrayDeque<>();
    for (Path root : roots) {
      if (root != null && seen.add(moduleKey(root))) {
        work.add(root);
      }
    }
    int count = 0;
    while (!work.isEmpty()) {
      Path current = work.poll();
      count++;
      for (String imported : importedModules(current)) {
        Path resolved = resolveWithImportDirs(cwd, imported, dirs);
        if (resolved != null && seen.add(moduleKey(resolved))) {
          work.add(resolved);
        }
      }
    }
    return count;
  }

  /** Closure size for one request: roots resolved like CLI operands. */
  private static int localRequestModuleCount(Request request) {
    java.util.List<Path> dirs = importDirs(request.extraFrontendArgs(), request.invocationCwd());
    java.util.List<Path> roots = new java.util.ArrayList<>();
    java.util.List<String> spellings = new java.util.ArrayList<>();
    spellings.add(request.sourceSpelling());
    spellings.addAll(request.extraSourceSpellings());
    for (String spelling : spellings) {
      Path resolved = resolveWithImportDirs(request.invocationCwd(), spelling, dirs);
      if (resolved != null) {
        roots.add(resolved);
      }
    }
    return localModuleClosureCount(request.invocationCwd(), roots, dirs);
  }

  /** Output spelling for Linking: cwd-relative when under the cwd. */
  private static String linkingOutputSpelling(Request request) {
    Path output = request.output().toAbsolutePath().normalize();
    Path cwd = request.invocationCwd().toAbsolutePath().normalize();
    return output.startsWith(cwd) ? cwd.relativize(output).toString() : output.toString();
  }

  /** Dedup key for one closure file: real path when readable. */
  private static String moduleKey(Path path) {
    try {
      return path.toRealPath().toString();
    } catch (java.io.IOException | RuntimeException e) {
      return path.toAbsolutePath().normalize().toString();
    }
  }

  /**
   * Dotted module names imported by one source, line-lexical over a
   * bounded head (see Note [Multi-module Linking progress in
   * SourceDriver]): a trimmed line opening with {@code import}, then
   * optional {@code qualified}/{@code safe} keywords, then the dotted
   * module token. Unreadable files yield no imports (fail-open leaf);
   * later lines of a continued import and imports inside comments or
   * strings are conservatively included or missed -- sizing only.
   */
  private static java.util.List<String> importedModules(Path source) {
    byte[] buffer = new byte[OPT_PRAGMA_SCAN_LIMIT];
    int total = 0;
    try (java.io.InputStream in = java.nio.file.Files.newInputStream(source)) {
      int read;
      while (total < buffer.length
          && (read = in.read(buffer, total, buffer.length - total)) != -1) {
        total += read;
      }
    } catch (java.io.IOException | SecurityException e) {
      return java.util.List.of();
    }
    String text = new String(buffer, 0, total, java.nio.charset.StandardCharsets.UTF_8);
    java.util.List<String> modules = new java.util.ArrayList<>();
    for (String line : text.split("\n", -1)) {
      String module = importedModuleOf(line.strip());
      if (module != null) {
        modules.add(module);
      }
    }
    return modules;
  }

  /** Dotted module named by one trimmed line, or null (see above). */
  private static String importedModuleOf(String trimmed) {
    if (!trimmed.startsWith("import")) {
      return null;
    }
    int k = 6;
    if (k >= trimmed.length() || (trimmed.charAt(k) != ' ' && trimmed.charAt(k) != '\t')) {
      return null;
    }
    while (k < trimmed.length()
        && (trimmed.charAt(k) == ' ' || trimmed.charAt(k) == '\t')) {
      k++;
    }
    // Optional qualified/safe keywords, in either order, each followed
    // by whitespace (Haskell permits {@code import qualified safe M}).
    for (int step = 0; step < 2; step++) {
      boolean advanced = false;
      for (String keyword : java.util.List.of("qualified", "safe")) {
        int after = k + keyword.length();
        if (trimmed.startsWith(keyword, k) && after < trimmed.length()
            && (trimmed.charAt(after) == ' ' || trimmed.charAt(after) == '\t')) {
          k = after;
          while (k < trimmed.length()
              && (trimmed.charAt(k) == ' ' || trimmed.charAt(k) == '\t')) {
            k++;
          }
          advanced = true;
          break;
        }
      }
      if (!advanced) {
        break;
      }
    }
    int start = k;
    while (k < trimmed.length()) {
      char c = trimmed.charAt(k);
      if (!Character.isLetterOrDigit(c) && c != '_' && c != '.') {
        break;
      }
      k++;
    }
    if (k <= start || !Character.isLetter(trimmed.charAt(start))) {
      return null;
    }
    String module = trimmed.substring(start, k);
    return module.endsWith(".") ? module.substring(0, module.length() - 1) : module;
  }

  /**
   * {@code -I} roots from forwarded frontend args, in command order.
   * Stock GHC's {@code -I} is the C-preprocessor include path, never a
   * Haskell module search root: these dirs discover only native
   * {@code .c}/{@code .h} companion operands (the testsuite shape
   * copying a header/helper beside the test {@code .hs} and naming it
   * via {@code -I<dir>}), never a Haskell source. Value-flag pairs are
   * skipped exactly like {@link #importDirs} so a consumed value is
   * never misread as an include dir.
   */
  private static java.util.List<Path> includeDirs(java.util.List<String> args, Path cwd) {
    java.util.List<Path> dirs = new java.util.ArrayList<>();
    for (int k = 0; k < args.size(); k++) {
      String arg = args.get(k);
      if (FRONTEND_VALUE_FLAGS.contains(arg)) {
        k++;
        continue;
      }
      if (FRONTEND_BOOL_FLAGS.contains(arg)) {
        continue;
      }
      String dir = NativeAssets.includeDirOf(arg);
      if (dir != null) {
        dirs.add(cwd.resolve(dir));
      }
    }
    return dirs;
  }

  /**
   * Resolve one native companion operand through the {@code -I} roots:
   * the spelled relative path itself under each root, in order, and
   * only a regular file counts (a directory named like a header is
   * never staged). No suffix probing and no module mapping: a bare
   * {@code helper} never guesses {@code helper.c} here.
   */
  private static Path resolveNativeAsset(
      String spelling, java.util.List<Path> dirs) {
    if (!NativeAssets.isNativeAssetSpelling(spelling) || spelling.indexOf('\0') >= 0) {
      return null;
    }
    String rel = spelling.startsWith("./") ? spelling.substring(2) : spelling;
    for (Path root : dirs) {
      try {
        Path cand = root.resolve(rel);
        if (java.nio.file.Files.isRegularFile(cand)) {
          return cand.toRealPath();
        }
      } catch (java.io.IOException | IllegalArgumentException | SecurityException e) {
        return null;
      }
    }
    return null;
  }

  /**
   * The spelling downstream stages can re-resolve from cwd: unchanged
   * when cwd alone resolves it, else the cwd-relative resolved path
   * (an {@code -i}-only find, e.g. {@code src/Top.hs} for {@code Top}).
   */
  private static String rewrittenSpelling(Path cwd, String spelling, Path resolved) {
    if (resolved == null || resolveSourceOperand(cwd, spelling) != null) {
      return spelling;
    }
    try {
      return cwd.relativize(resolved).toString();
    } catch (IllegalArgumentException e) {
      return resolved.toString();
    }
  }

  /** Stock GHC's exit-1 refusal for one unresolvable `--make` target. */
  private static int missingTargetError(String spelling) {
    if (spelling.endsWith(".hs") || spelling.endsWith(".lhs") || spelling.endsWith(".hs-boot")
        || spelling.indexOf('/') >= 0 || spelling.indexOf('\\') >= 0) {
      System.err.println("<no location info>: error: [GHC-49196] Can't find " + spelling);
      System.err.println();
      return 1;
    }
    if (isModuleName(spelling)) {
      System.err.println("<no location info>: error: [GHC-82272]");
      System.err.println("    module \u2018" + spelling + "\u2019 cannot be found locally");
      System.err.println();
      return 1;
    }
    System.err.println(
        "target \u2018" + spelling + "\u2019 is not a module name or a source file");
    return 1;
  }

  /*
   * Note [W282 extension-mismatch operands are linker inputs]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Stock GHC 9.14 treats an operand whose extension is neither a
   * Haskell suffix (`.hs`/`.lhs`/`.hs-boot`) nor the `-x` extension in
   * effect at that operand as a linker input: with `-c` and no other
   * target it warns `the following files would be used as linker
   * inputs...` and refuses `no input files` (exit 1), and a missing
   * `.hs-boot` operand is `<command line>: does not exist:` (exit 1).
   * The driver answered its exit-2 usage banner instead. Native
   * companions keep their staged lane; mixed operand lists keep the
   * historical usage refusal (the frontend owns the mixed wording).
   */
  private static int extensionMismatchError(
      java.util.List<String> spellings,
      java.util.List<String> extensions,
      java.util.List<Path> resolved) {
    for (int k = 0; k < spellings.size(); k++) {
      if (spellings.get(k).endsWith(".hs-boot") && resolved.get(k) == null) {
        System.err.println("<command line>: does not exist: " + spellings.get(k));
        return 1;
      }
    }
    java.util.List<String> linkerInputs = new java.util.ArrayList<>();
    for (int k = 0; k < spellings.size(); k++) {
      String spelling = spellings.get(k);
      if (!isExtensionMismatch(spelling, extensions.get(k))
          || NativeAssets.isNativeAssetSpelling(spelling)) {
        return -1;
      }
      linkerInputs.add(spelling);
    }
    System.err.println("Warning: the following files would be used as linker inputs, "
        + "but linking is not being done: " + String.join(" ", linkerInputs));
    System.err.println("ghc: no input files");
    System.err.println("Usage: For basic information, try the `--help' option.");
    return 1;
  }

  /** True when {@code spelling} carries a non-Haskell extension for its `-x` state. */
  private static boolean isExtensionMismatch(String spelling, String extInEffect) {
    int slash = Math.max(spelling.lastIndexOf('/'), spelling.lastIndexOf('\\'));
    int dot = spelling.lastIndexOf('.');
    if (dot <= slash || dot == spelling.length() - 1) {
      return false;
    }
    if (extInEffect != null) {
      return false;
    }
    String suffix = spelling.substring(dot + 1);
    return !suffix.equals("hs") && !suffix.equals("lhs") && !suffix.equals("hs-boot");
  }

  private static boolean isModuleName(String spelling) {
    if (spelling.isEmpty()) {
      return false;
    }
    for (String segment : spelling.split("\\.", -1)) {
      if (segment.isEmpty() || !Character.isUpperCase(segment.charAt(0))) {
        return false;
      }
      for (int k = 1; k < segment.length(); k++) {
        char c = segment.charAt(k);
        if (!Character.isLetterOrDigit(c) && c != '_' && c != '\'') {
          return false;
        }
      }
    }
    return true;
  }

  /**
   * Fail closed on malformed {@code -O} shapes ({@code -Ofoo}, {@code
   * -O-1}, ...): anything starting with {@code -O} that
   * {@link #normalizeOptLevel} does not accept is a usage error, never
   * a silent default.
   */
  public static String checkMalformedOpt(String arg) {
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
    // Per-request isolation (resident worker): --pkg-cas-dir publishes its
    // value through this system property (see {@link #runRequest}); snapshot
    // and restore it so a flagged request can never leak its cache directory
    // into a later flagless request in the same JVM. Cold runs restore to the
    // launcher's own value (unset), byte-identical to the historical route.
    String prevCasDir = System.getProperty(
        ghcjvm.compiler.driver.PkgCasDriverCache.PROP_DIR);
    String prevClosureDocs = System.getProperty(EXTRA_CLOSURE_DOCS_PROP);
    String prevClosureJar = System.getProperty(EXTRA_CLOSURE_JAR_PROP);
    try {
      return runRequest(argv);
    } finally {
      restoreProperty(ghcjvm.compiler.driver.PkgCasDriverCache.PROP_DIR, prevCasDir);
      restoreProperty(EXTRA_CLOSURE_DOCS_PROP, prevClosureDocs);
      restoreProperty(EXTRA_CLOSURE_JAR_PROP, prevClosureJar);
    }
  }

  /** Restores one system property to a snapshot value (null clears it). */
  private static void restoreProperty(String key, String previous) {
    if (previous == null) {
      System.clearProperty(key);
    } else {
      System.setProperty(key, previous);
    }
  }

  /** Applies one {@code -Dkey=value} backend flag token as a system property. */
  private static void applyDefine(String token) {
    String kv = token.substring(2);
    int eq = kv.indexOf('=');
    if (eq > 0) {
      System.setProperty(kv.substring(0, eq), kv.substring(eq + 1));
    }
  }

  /**
   * Runs the pipeline with this request's profiling codegen properties in
   * effect. The cold compiler child receives {@code -Dghcjvm.codegen.prof}
   * and {@code -Dghcjvm.codegen.profScope} through its launcher argv (see
   * {@code driver.DriverPipeline#compileJvmArgs}); the resident in-process
   * lane has no launcher, so the same tokens are applied ambiently for the
   * call and restored afterwards, keeping warm output byte-identical to cold
   * and keeping a profiling request from arming later plain requests.
   */
  private static Result compileScoped(Request request, java.util.List<String> extraFrontendArgs) {
    String prevProf = System.getProperty("ghcjvm.codegen.prof");
    String prevScope = System.getProperty("ghcjvm.codegen.profScope");
    try {
      for (String token : CcsProfPhaseHook.compileJvmArgsFor(extraFrontendArgs)) {
        applyDefine(token);
      }
      for (String token : CcsProfPhaseHook.compileJvmScopeArgsFor(extraFrontendArgs)) {
        applyDefine(token);
      }
      return compile(request);
    } finally {
      restoreProperty("ghcjvm.codegen.prof", prevProf);
      restoreProperty("ghcjvm.codegen.profScope", prevScope);
    }
  }

  /**
   * W274: whitespace-joined flag tokens expand before parsing. The
   * testsuite harness splits its way flags on whitespace, so a row
   * whose diagnostic pair ({@code -fshow-warning-groups} +
   * {@code -fno-diagnostics-show-caret}, source-span/caret and
   * warning-group rendering) or own flags
   * ({@code -fdefer-type-errors -fno-max-valid-hole-fits},
   * {@code -freduction-depth=10 <pair>}) arrives as one joined token
   * must reach the parser as separate tokens: ridden whole, stock GHC
   * banners the joined spelling unrecognised and the -p/-v gates name
   * the whole token instead of the bad part. Only dash-led tokens
   * whose every whitespace-separated part is dash-led expand; a value
   * or source spelling containing spaces is never split.
   *
   * <p>W275-s4d: the all-dash-led rule never expanded the defining
   * {@code th/} pair {@code -XTemplateHaskell -package
   * template-haskell} (the value part is not dash-led), a joined
   * {@code +RTS ... -RTS} bracket carrying values, or a joined token
   * ending in a bare value flag: each rode whole to the frontend as
   * one bogus argv token (or died as a bogus source operand), so
   * {@code th/} and {@code annotations/} {@code should_fail}
   * diagnostics never propagated. Expansion is now value-aware: a
   * token expands only when a left-to-right walk mirroring the
   * parser's own consumption (value flags and bare {@code -opt*}
   * prefixes consume the next part literally, an {@code +RTS}
   * bracket consumes through its terminator) classifies every part;
   * any stray non-dash-led part keeps the whole token whole, and a
   * source spelling containing spaces is never split.
   */
  private static String[] expandJoinedFlagTokens(String[] argv) {
    java.util.List<String> out = new java.util.ArrayList<>(argv.length);
    for (String arg : argv) {
      boolean joined = arg.length() > 1
          && (arg.charAt(0) == '-' || arg.startsWith("+RTS"))
          && (arg.indexOf(' ') >= 0 || arg.indexOf('\t') >= 0);
      if (joined) {
        String[] parts = arg.trim().split("\\s+");
        if (parts.length > 1 && joinedPartsClassify(parts)) {
          out.addAll(java.util.List.of(parts));
          continue;
        }
      }
      out.add(arg);
    }
    return out.toArray(new String[0]);
  }

  /**
   * True when every part of one joined token is classified by the
   * same consumption walk the parser below applies (see the
   * {@code expandJoinedFlagTokens} note): value-taking parts consume
   * the next part literally (a trailing value flag classifies too;
   * the parser owns its missing-argument refusal), an {@code +RTS}
   * bracket consumes through {@code -RTS}/{@code --RTS}/{@code --}
   * or end of token, and any other part must be dash-led. The first
   * part must itself be dash-led or open an {@code +RTS} bracket.
   */
  private static boolean joinedPartsClassify(String[] parts) {
    if (!(isDashLed(parts[0]) || parts[0].equals("+RTS"))) {
      return false;
    }
    boolean inBracket = false;
    for (int k = 0; k < parts.length; k++) {
      String part = parts[k];
      if (inBracket) {
        if (part.equals("-RTS") || part.equals("--RTS") || part.equals("--")) {
          inBracket = false;
        }
        continue;
      }
      if (part.equals("+RTS")) {
        inBracket = true;
        continue;
      }
      if (consumesJoinedValue(part)) {
        k++;
        continue;
      }
      if (!isDashLed(part)) {
        return false;
      }
    }
    return true;
  }

  /** Dash-led part shape shared by the joined-token walk (len &gt; 1). */
  private static boolean isDashLed(String token) {
    return token.length() > 1 && token.charAt(0) == '-';
  }

  /**
   * True when {@code token} consumes the next argv part literally
   * under the parser's own lanes: an exact value flag, a bare
   * {@code -opt*} prefix, {@code -o}, or bare {@code -H}.
   */
  // W280: payload-taking warning prefixes with an empty payload
  // (stock GHC 9.14: missing-argument banner, exit 1; -Wfoo= and
  // -Wno-warn= instead earn its unrecognised-warning-flag warning).
  private static boolean isEmptyPayloadWarningFlag(String token) {
    return token.equals("-W=") || token.equals("-Werror=")
        || token.equals("-Wwarn=") || token.equals("-Wno-error=");
  }

  /*
   * Note [W285 sourceless -unit @file make lane]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Stock `ghc --make -unit @<file>` takes its targets from the unit
   * definition file (e.g. `-i -i. A -reexported-module B ...
   * -this-unit-id unit-warnings`): no positional operand exists, so
   * the driver answered no-input-files (or a fabricated source name)
   * instead of letting the frontend emit the unit diagnostics
   * (GHC-38189/GHC-68286). Resolve the file's bare target words
   * (value-flag pairs consumed exactly like the argv lane) as the
   * operands; `-unit @<file>` itself still rides verbatim for the
   * frontend's own wording. Missing, oversized, absolute, or
   * escaping unit files yield no targets and keep the fail-closed
   * no-input-files refusal.
   */
  private static java.util.List<String> unitFileTargets(
      java.nio.file.Path cwd, java.util.List<String> frontendArgs) {
    java.util.List<String> targets = new java.util.ArrayList<>();
    for (int k = 0; k + 1 < frontendArgs.size(); k++) {
      if (!frontendArgs.get(k).equals("-unit")) {
        continue;
      }
      String value = frontendArgs.get(k + 1);
      if (!value.startsWith("@") || value.length() < 2) {
        continue;
      }
      String rel = value.substring(1);
      if (java.nio.file.Path.of(rel).isAbsolute() || rel.indexOf('\0') >= 0) {
        continue;
      }
      java.nio.file.Path file = cwd.resolve(rel).normalize();
      if (!file.startsWith(cwd) || !java.nio.file.Files.isRegularFile(file)) {
        continue;
      }
      String text;
      try {
        if (java.nio.file.Files.size(file) > 1_000_000L) {
          continue;
        }
        text = java.nio.file.Files.readString(file, java.nio.charset.StandardCharsets.UTF_8);
      } catch (java.io.IOException | RuntimeException e) {
        continue;
      }
      String[] tokens = text.trim().split("\\s+");
      for (int j = 0; j < tokens.length; j++) {
        String tok = tokens[j];
        if (tok.isEmpty()) {
          continue;
        }
        if (FRONTEND_VALUE_FLAGS.contains(tok) || tok.equals("-o")) {
          j++;
          continue;
        }
        if (!tok.startsWith("-")) {
          targets.add(tok);
        }
      }
    }
    return targets;
  }

  private static boolean consumesJoinedValue(String token) {
    return FRONTEND_VALUE_FLAGS.contains(token)
        || NativeAssets.isBareOptPrefix(token)
        || NativeAssets.emptyEqOptPrefix(token) != null
        || token.equals("-o") || token.equals("-H");
  }

  private static int runRequest(String[] argv) {
    argv = expandJoinedFlagTokens(argv);
    String output = null;
    String opt = "-O1";
    double timeoutS = 1800;
    boolean timings = false;
    boolean prune = false;
    boolean compileOnly = false;
    boolean makeSeen = false;
    boolean verbose = false;
    boolean verbosityExplicit = false;
    Boolean frontendCotuneOpt = null;
    java.util.List<String> sourceArgs = new java.util.ArrayList<>();
    // W282: `-x <ext>` in effect at each operand (`null` before any `-x`).
    String currentExtension = null;
    java.util.List<String> sourceExtensions = new java.util.ArrayList<>();
    java.util.List<String> extraFrontendArgs = new java.util.ArrayList<>();
    // W275: a value-taking flag riding lone at end of argv (no token
    // follows) is GHC's missing-argument refusal, which outranks the
    // no-input-files refusal when no operand survives either.
    String trailingMissingArg = null;
    for (int i = 0; i < argv.length; i++) {
      String arg = argv[i];
      // Verbosity is last-wins: -v / -v1+ select chatter, an explicit
      // -v0 stays quiet. Every -v-led token is GHC's OptIntSuffix
      // flag, so -v=<n> and negative levels parse like GHC while a
      // non-integer suffix (-vfoo, -version) takes GHC's
      // malformed-integer banner (exit 1), never unrecognised-flag.
      // See Note [Frontend verbosity defaults to the ghc binary]:
      // only an explicitly-settled flag shapes the frontend argv;
      // unset leaves the ghc default in place.
      if (arg.startsWith("-v")) {
        Boolean enabled = verboseEnabled(arg);
        if (enabled == null) {
          return malformedIntegerError(arg);
        }
        verbose = enabled;
        verbosityExplicit = true;
        continue;
      }
      // W274: remaining -v suffixes follow GHC's OptIntSuffix grammar
      // (optional '=', optional '-', digits): valid spellings (-v=1,
      // -v-1, -v=-1) settle verbosity explicitly; anything else is
      // GHC's malformed-integer banner (exit 1, no blank line), never
      // the unrecognised-flag banner. Verified against stock ghc.
      if (arg.startsWith("-v") && arg.length() > 2) {
        String rest = arg.substring(2);
        if (rest.startsWith("=")) {
          rest = rest.substring(1);
        }
        boolean negative = rest.startsWith("-");
        String digits = negative ? rest.substring(1) : rest;
        boolean allDigits = !digits.isEmpty();
        boolean anyNonZero = false;
        for (int k = 0; k < digits.length(); k++) {
          char c = digits.charAt(k);
          if (c < '0' || c > '9') {
            allDigits = false;
            break;
          }
          anyNonZero |= c != '0';
        }
        if (!allDigits) {
          return malformedOptError(arg);
        }
        verbose = anyNonZero && !negative;
        verbosityExplicit = true;
        continue;
      }
      switch (arg) {
        case "--help":
          System.out.print(USAGE);
          return 0;
        case "--version":
        case "-V":
          System.out.println(VERSION + "; java: " + System.getProperty("java.version", "?"));
          return 0;
        case "-o":
          if (++i >= argv.length) {
            return missingArgumentError("-o");
          }
          output = argv[i];
          break;
        case "-c":
        case "-fno-link":
          compileOnly = true;
          break;
        case "--make":
          makeSeen = true;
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
        case "--pkg-cas-dir":
          if (++i >= argv.length) {
            return usageError("missing value for --pkg-cas-dir");
          }
          if (argv[i].isEmpty()) {
            return usageError("missing value for --pkg-cas-dir");
          }
          System.setProperty(
              ghcjvm.compiler.driver.PkgCasDriverCache.PROP_DIR, argv[i]);
          break;
        default:
          // W275: --show-iface is a GHC query mode, never a compile
          // target: it consumes the next token literally (even a
          // dash-led one) or its =-joined value, then refuses exactly
          // like stock GHC (missing argument / unreadable file /
          // magic mismatch), exit 1. See Note [W275 should_fail driver
          // banner parity] below.
          if (arg.equals("--show-iface") || arg.startsWith("--show-iface=")) {
            String value;
            if (arg.equals("--show-iface")) {
              if (i + 1 >= argv.length) {
                return missingArgumentError(arg);
              }
              value = argv[++i];
            } else {
              value = arg.substring("--show-iface=".length());
              if (value.isEmpty()) {
                return missingArgumentError(arg);
              }
            }
            return showIfaceRefusal(value);
          }
          // Slice 4 program cache directory in =-joined spelling; a
          // bare prefix with no value fails closed with exit 2.
          if (arg.startsWith("--pkg-cas-dir=")) {
            String value = arg.substring("--pkg-cas-dir=".length());
            if (value.isEmpty()) {
              return usageError("missing value for --pkg-cas-dir");
            }
            System.setProperty(
                ghcjvm.compiler.driver.PkgCasDriverCache.PROP_DIR, value);
            break;
          }
          // GHC -O spellings beyond the exact case labels above (such
          // as -O3, which clamps to -O2 per DynFlags) normalize here;
          // malformed -O shapes (-Ofoo, -O-1) fail closed with GHC's
          // own malformed-integer banner, exit 1 (see unknownFlagError).
          if (arg.startsWith("-O")) {
            String bad = checkMalformedOpt(arg);
            if (bad != null) {
              return malformedOptError(arg);
            }
            opt = normalizeOptLevel(arg);
            break;
          }
          // WO-COMPILE-TRIAGE (extended by WO-STDERR-FRONTEND-GAP):
          // frontend-bound GHC flags beyond the -d/-f/-W/-X single
          // tokens. Order is load-bearing: exact value flags match
          // before the joined -D/-U/-I/-i prefix rule
          // (-ignore-package starts with -i and must pair with its
          // value, never ride as a joined include path) and before
          // the -m machine-flag rule (-main-is pairs with its value,
          // never rides as a machine flag). Boolean shapes (-w, -cpp,
          // -haddock, -no-haddock, -no-hs-main, -static,
          // -hide-all-packages, -prof), -v<n> verbosity (handled
          // above), joined -D/-U/-I/-i shapes, and lone -I/-i/-D/-U/
          // -RTS shapes ride verbatim -- the frontend (real GHC)
          // validates them loudly. Value-taking shapes
          // (-package/-package-db/-main-is/-with-rtsopts/-outputdir/
          // -odir/-hidir/-stubdir/-dumpdir/-ohi/-fplugin/
          // -dinline-check/... and -optc/-optP/...) consume the next
          // token with the flag,
          // literally like GHC (even a dash-led value such as -optc
          // -O2 rides along; the frontend validates it), so a
          // directory or package name is never misread as the source
          // file. A trailing value flag rides lone (GHC reports the
          // missing argument itself); only any other unknown -o*
          // shape that would otherwise cluster into -o fails closed
          // with exit 2.
          if (FRONTEND_BOOL_FLAGS.contains(arg)) {
            extraFrontendArgs.add(arg);
            break;
          }
          if (arg.startsWith("-#include")) {
            // W277-s4b: bare -#include rides via FRONTEND_BOOL_FLAGS;
            // the joined Prefix spelling (-#include<file>) is equally
            // stock GHC (deprecated no-op warning, rc 0 verified), so
            // it rides whole for the frontend's own wording instead
            // of this driver's unrecognised-flag banner.
            extraFrontendArgs.add(arg);
            break;
          }
          if (arg.equals("-px")) {
            // -px arms CCS-annotated exception traces (the
            // compile-time half of +RTS -xc): it rides verbatim to
            // the frontend like -prof, which validates loudly, and
            // CcsProfPhaseHook maps it onto -Dghcjvm.rts.xc=true.
            extraFrontendArgs.add(arg);
            break;
          }
          if (FRONTEND_VALUE_FLAGS.contains(arg)) {
            if (i + 1 >= argv.length) {
              // W282: a trailing bare -x is stock's unrecognised-flag
              // refusal (with suggestions), never missing-argument.
              if (arg.equals("-x")) {
                return unknownFlagError(arg);
              }
              trailingMissingArg = arg;
              extraFrontendArgs.add(arg);
              break;
            }
            extraFrontendArgs.add(arg);
            String valueToken = argv[++i];
            if (arg.equals("-x")) {
              currentExtension = valueToken;
            }
            extraFrontendArgs.add(valueToken);
            break;
          }
          if (arg.indexOf('=') >= 0
              && FRONTEND_VALUE_FLAGS.contains(
                  arg.substring(0, arg.indexOf('=')))) {
            // -package=ghc-prim: GHC HasArg flags accept the
            // =-joined spelling (dropEq); the whole token rides
            // verbatim and consumes nothing further. W275: an empty
            // =-joined value (-odir=) consumes the NEXT token exactly
            // like GHC (verified against stock ghc 9.14: `-odir=
            // Foo.hs` leaves no input files), and a trailing empty
            // =-joined flag is GHC's missing-argument refusal naming
            // the whole token, `=` included.
            if (arg.indexOf('=') == arg.length() - 1) {
              // W277-s4b: -hpcdir/-F are not HasArg flags in stock GHC
              // 9.14 (verified: `-hpcdir=` and `-F=` banner
              // unrecognised, `-hpcdir<dir>`/`-F<prog>` joined forms
              // likewise, while -stubdir accepts both joined and =-joined
              // spellings). Their empty-eq forms never consume the
              // next token; banner them like every other
              // unrecognised spelling instead of eating a source.
              String eqPrefix = arg.substring(0, arg.indexOf('='));
              if (eqPrefix.equals("-hpcdir") || eqPrefix.equals("-F") || eqPrefix.equals("-x")) {
                // W282: stock GHC has no =-joined -x either (bannered).
                return unknownFlagError(arg);
              }
              if (i + 1 >= argv.length) {
                return missingArgumentError(arg);
              }
              extraFrontendArgs.add(arg.substring(0, arg.indexOf('=')));
              extraFrontendArgs.add(argv[++i]);
              break;
            }
            extraFrontendArgs.add(arg);
            break;
          }
          // Joined Prefix package spellings (-packagefoo, -package-idfoo,
          // -package-db<path>, -hide-packagefoo, ...): split into the
          // separate flag/value pair stock GHC equates them with, before
          // the -p gate below misreads them as bad profiling options
          // (the profiling hook likewise only knows exact value flags).
          // Longest flags are listed first above, so -package-idfoo
          // splits at -package-id, never at -package.
          String prefixFlag = UnitPaths.prefixFlag(arg);
          if (prefixFlag != null) {
            extraFrontendArgs.add(prefixFlag);
            extraFrontendArgs.add(arg.substring(prefixFlag.length()));
            break;
          }
          // W277-s4b: joined Prefix spellings stock GHC accepts for
          // the foreign-stub/hsc2hs lane (`-stubdir<dir>` writing
          // <M>_stub.h, `-pgmF<hsc2hs>` naming the Haskell
          // preprocessor; both verified against stock ghc 9.14).
          // Split into the separate flag/value pair like the package
          // Prefix lane above, before the -p gate misreads -pgmF...
          // as a profiling option: the split pair also feeds the
          // blocked-stubdir precheck and the profiling hook's
          // value-flag skip exactly like the separate spelling.
          // (-hpcdir/-F joined forms stay unrecognised: stock GHC
          // rejects them, verified.)
          if (arg.startsWith("-stubdir") && arg.length() > 8
              && arg.charAt(8) != '=') {
            extraFrontendArgs.add("-stubdir");
            extraFrontendArgs.add(arg.substring(8));
            break;
          }
          if (arg.startsWith("-pgmF") && arg.length() > 5
              && arg.charAt(5) != '=') {
            extraFrontendArgs.add("-pgmF");
            extraFrontendArgs.add(arg.substring(5));
            break;
          }
          if ((arg.startsWith("-D") && arg.length() > 2)
              || (arg.startsWith("-U") && arg.length() > 2)
              || (arg.startsWith("-L") && arg.length() > 2)
              || (arg.startsWith("-l") && arg.length() > 2)
              || (arg.startsWith("-I") && arg.length() > 2)
              || (arg.startsWith("-hisuf") && arg.length() > 6)
              || (arg.startsWith("-hcsuf") && arg.length() > 6)
              || (arg.startsWith("-hiesuf") && arg.length() > 7)
              || (arg.startsWith("-i") && arg.length() > 2)) {
            // W276: bare -I/-L Prefix shapes (and their empty-eq
            // spellings -I=/-L=) are stock GHC missing-argument
            // errors, never consumers: ride whole and let the
            // no-source lane name the missing argument.
            if (NativeAssets.isEmptyEqPrefixInclude(arg)) {
              trailingMissingArg = arg;
            }
            extraFrontendArgs.add(arg);
            break;
          }
          if (FRONTEND_LONE_FLAGS.contains(arg)) {
            if (NativeAssets.isBarePrefixInclude(arg)) {
              trailingMissingArg = arg;
            }
            extraFrontendArgs.add(arg);
            break;
          }
          if (arg.startsWith("-opt") && arg.length() > 4) {
            // GHC -opt* flags take both joined (-optlcfoo) and
            // separate (-optlc foo) spellings. Only an exact bare
            // prefix consumes the next token; any longer token
            // (joined suffix or =-joined form) rides whole, so the
            // source operand is never eaten as a flag value.
            // W276: an empty-eq spelling (-optc=) is the exception
            // (stock GHC 9.14 verified): it consumes the next token
            // as its value, and trailing it alone is the
            // missing-argument refusal naming the whole token.
            if (NativeAssets.emptyEqOptPrefix(arg) != null) {
              if (i + 1 >= argv.length) {
                trailingMissingArg = arg;
                extraFrontendArgs.add(arg);
                break;
              }
              extraFrontendArgs.add(arg);
              extraFrontendArgs.add(argv[++i]);
              break;
            }
            if (arg.indexOf('=') >= 0 || !FRONTEND_OPT_BARE_PREFIXES.contains(arg)) {
              extraFrontendArgs.add(arg);
              break;
            }
            if (i + 1 >= argv.length) {
              trailingMissingArg = arg;
              extraFrontendArgs.add(arg);
              break;
            }
            extraFrontendArgs.add(arg);
            extraFrontendArgs.add(argv[++i]);
            break;
          }
          if (arg.equals("-H") || (arg.startsWith("-H") && arg.length() > 2)) {
            // GHC -H heap-size: bare -H consumes the next token,
            // joined -H100m rides whole (stock accepts both).
            extraFrontendArgs.add(arg);
            if (arg.equals("-H") && i + 1 < argv.length) {
              extraFrontendArgs.add(argv[++i]);
            } else if (arg.equals("-H")) {
              trailingMissingArg = arg;
            }
            break;
          }
          if (arg.equals("+RTS")) {
            // +RTS ... -RTS brackets runtime flags; everything
            // through the matching -RTS rides verbatim. Without a
            // terminator GHC consumes to the end of the command
            // line, so the driver does the same and lets the
            // frontend report GHC's own error for the degenerate
            // shape.
            extraFrontendArgs.add(arg);
            while (i + 1 < argv.length && !argv[i + 1].equals("-RTS")) {
              extraFrontendArgs.add(argv[++i]);
            }
            if (i + 1 < argv.length) {
              extraFrontendArgs.add(argv[++i]);
            }
            break;
          }
          if (arg.equals("-rtsopts") || arg.startsWith("-rtsopts=")) {
            extraFrontendArgs.add(arg);
            break;
          }
          if (arg.equals("-j") || isJDigits(arg)) {
            // -j/-j<n> parallelism normalizes to -j1: the frontend
            // runs pinned GHC deterministically single-job, so
            // outputs are identical and only wall time differs.
            // -j0 is invalid in GHC itself and rides verbatim so GHC
            // reports it; an unparsable digit string also rides for
            // GHC's own malformed-integer error.
            int jobs = 1;
            boolean parsed = arg.equals("-j");
            if (!parsed) {
              try {
                jobs = Integer.parseInt(arg.substring(2));
                parsed = true;
              } catch (NumberFormatException e) {
                parsed = false;
              }
            }
            if (parsed && jobs != 0) {
              extraFrontendArgs.add("-j1");
            } else {
              extraFrontendArgs.add(arg);
            }
            break;
          }
          if (arg.startsWith("-j") && arg.length() > 2) {
            // Non-digit -j suffix (e.g. -jx) rides for GHC's own
            // malformed-integer error.
            extraFrontendArgs.add(arg);
            break;
          }
          if (arg.startsWith("-m") && arg.length() > 2
              && !arg.equals("-main-is")) {
            // -m machine/arch flags (-msse4.2, -march=...): GHC
            // accepts them and the frontend has no refusal for them.
            extraFrontendArgs.add(arg);
            break;
          }
          if (arg.equals("-m")) {
            // A bare -m matches no GHC flag; it rides so the
            // frontend reports GHC's own unrecognised-flag error.
            extraFrontendArgs.add(arg);
            break;
          }
          if (arg.equals("-g") || (arg.startsWith("-g") && arg.length() > 2)) {
            // -g/-g<n> debug info: accepted by GHC, rides verbatim;
            // the frontend's own -g refusal (unmeasured
            // object-emission boundary) stays the honest reporter.
            extraFrontendArgs.add(arg);
            break;
          }
          if (arg.startsWith("-o") && arg.length() > 2) {
            return unknownFlagError(arg);
          }
          // GHC-namespaced single-token flags (-d, -f, -W, -X) are not
          // driver options: they travel verbatim to the frontend (which
          // is GHC and validates them loudly). Everything else starting
          // with a dash stays a usage error, exactly as before.
          // (-dumpdir takes a separate value, so it is consumed above,
          // never here; the remaining -d shapes are single tokens.)
          if (arg.startsWith("-W")) {
            // W280: -Werror=/-Wwarn=/-Wno-error=/-W= carry an empty
            // payload: stock GHC's missing-argument refusal outranks
            // no-input-files, so arm trailingMissingArg like a
            // trailing value flag; with a source present the token
            // still rides to the frontend for its own banner.
            if (isEmptyPayloadWarningFlag(arg)) {
              trailingMissingArg = arg;
            }
            extraFrontendArgs.add(arg);
            break;
          }
          if (arg.startsWith("-d")
              || arg.startsWith("-f")
              || arg.startsWith("-X")) {
            extraFrontendArgs.add(arg);
            break;
          }
          if (arg.startsWith("-p")) {
            // Fail closed on invalid profiling spellings (anything
            // -p-led that is not -prof, -px, or a value flag
            // consumed above, such as -package): never silently
            // accept a profiling request the hook cannot route.
            // (-po travels inside +RTS ... -RTS, never bare.)
            // Formerly "unknown profiling option: ..."; GHC itself
            // calls bad -p spellings unrecognised flags, exit 1.
            return unknownFlagError(arg);
          }
          if (arg.startsWith("-")) {
            return unknownFlagError(arg);
          }
          sourceArgs.add(arg);
          sourceExtensions.add(currentExtension);
          break;
      }
    }
    // Profiling validation fails closed with exit 2: an invalid
    // -p... token or a malformed +RTS bracket in the collected
    // frontend flags never reaches the frontend.
    try {
      CcsProfPhaseHook.parse(extraFrontendArgs);
    } catch (IllegalArgumentException e) {
      return usageError(e.getMessage());
    }
    if (sourceArgs.isEmpty()) {
      if (trailingMissingArg != null) {
        return missingArgumentError(trailingMissingArg);
      }
      // W285: sourceless `--make -unit @<file>` takes its operands
      // from the unit definition (see unitFileTargets); no targets
      // keeps the fail-closed no-input-files refusal.
      if (makeSeen) {
        java.nio.file.Path cwdNow = java.nio.file.Path
            .of(System.getProperty("user.dir", ".")).toAbsolutePath().normalize();
        java.util.List<String> unitTargets = unitFileTargets(cwdNow, extraFrontendArgs);
        for (String target : unitTargets) {
          sourceArgs.add(target);
          sourceExtensions.add(null);
        }
      }
      if (sourceArgs.isEmpty()) {
        return noInputFilesError();
      }
    }
    java.nio.file.Path cwd =
        java.nio.file.Path.of(System.getProperty("user.dir", ".")).toAbsolutePath();
    // Redundant same-file spellings (ghc A.hs A): GHC collects every
    // non-flag operand as a target wherever it appears and reports the
    // duplicate itself (GHC-29235, byte-identical to stock), so the
    // driver forwards every spelling resolving to the single entry file
    // instead of refusing it. An explicit `.hs` operand selects file
    // mode: distinct files stay a usage error (exit 2), exactly as
    // before. All-bare positionals select `ghc --make` mode: every
    // spelling resolving to a distinct `.hs` file rides as an additional
    // frontend root, because upstream builds the union of its roots
    // (rename/should_compile T17832 passes `T17832M1 T17832M2` and its
    // golden records both `[1 of 2]`/`[2 of 2]` progress lines, which no
    // single-entry lane can ever produce). The entry keeps the first .hs
    // spelling; the remaining spellings ride the request in typed order
    // for GHC's own duplicate-or-union report.
    String source = null;
    java.util.List<String> extraSourceSpellings = new java.util.ArrayList<>();
    java.util.List<Path> resolvedSources = new java.util.ArrayList<>();
    java.util.List<Path> importDirs = importDirs(extraFrontendArgs, cwd);
    java.util.List<Path> includeDirs = includeDirs(extraFrontendArgs, cwd);
    for (String spelling : sourceArgs) {
      Path resolved = resolveWithImportDirs(cwd, spelling, importDirs);
      if (resolved == null) {
        // W277-s4d: a native `.c`/`.h` companion living only under a
        // `-I` root (testsuite headers/helpers copied beside the test)
        // stages through that root; Haskell operands never do.
        resolved = resolveNativeAsset(spelling, includeDirs);
      }
      resolvedSources.add(resolved);
    }
    int entryIndex = -1;
    for (int k = 0; k < sourceArgs.size(); k++) {
      String spelling = sourceArgs.get(k);
      // W282: `-x <ext>` overrides the filename extension entirely, so
      // any operand under an in-effect `-x` is a Haskell input.
      boolean xMatch = sourceExtensions.get(k) != null;
      if ((spelling.endsWith(".hs") || spelling.endsWith(".lhs") || spelling.endsWith(".hs-boot")
              || xMatch) && resolvedSources.get(k) != null) {
        entryIndex = k;
        break;
      }
    }
    if (entryIndex < 0) {
      // See Note [Bare multimod tops resolve like GHC targets] in
      // {@code driver.SourceCompile}: a bare upstream `ghc --make
      // <Top>` spelling (the matrix `entry_spelling` for
      // `multimod_compile`) admits exactly like the Python driver's
      // `_select_source_spellings` fallback -- first spelling
      // resolving to an existing `.hs` file, caller spelling kept.
      for (int k = 0; k < sourceArgs.size(); k++) {
        java.nio.file.Path resolved = resolvedSources.get(k);
        if (resolved != null && (resolved.toString().endsWith(".hs")
            || resolved.toString().endsWith(".lhs"))) {
          entryIndex = k;
          break;
        }
      }
    }
    if (entryIndex < 0) {
      if (makeSeen) {
        return missingTargetError(sourceArgs.get(0));
      }
      int mismatch = extensionMismatchError(sourceArgs, sourceExtensions, resolvedSources);
      if (mismatch >= 0) {
        return mismatch;
      }
      return usageError("need one existing .hs file, got: " + sourceArgs.get(0));
    }
    Path entryPath = resolvedSources.get(entryIndex);
    // File mode (any explicit `.hs` operand, the `ghc -c` shape) keeps
    // the single-file contract: only same-file spellings ride. Make mode
    // (all-bare tops, the `ghc --make` shape) forwards every additional
    // resolved `.hs` root so the frontend builds the upstream union.
    boolean fileMode = false;
    for (int k = 0; k < sourceArgs.size(); k++) {
      String spelling = sourceArgs.get(k);
      String extInEffect = sourceExtensions.get(k);
      if (spelling.endsWith(".hs") || spelling.endsWith(".lhs") || spelling.endsWith(".hs-boot")
          || extInEffect != null) {
        fileMode = true;
        break;
      }
    }
    // W275: link mode (`-o` outside `-c`) with no `module Main` target
    // is stock GHC's GHC-95379 refusal (single- and multi-target, file
    // and `--make` spellings alike; verified against stock ghc 9.14),
    // never this driver's only-one-source usage banner. A target with
    // no module header is implicitly `Main` in GHC, so an unparseable
    // header counts as present and keeps the historical lanes below.
    if (output != null && !compileOnly) {
      boolean seenMain = false;
      boolean seenNonMain = false;
      boolean allResolved = true;
      for (int k = 0; k < sourceArgs.size(); k++) {
        Path resolved = resolvedSources.get(k);
        if (resolved == null
            || !(resolved.toString().endsWith(".hs")
                || resolved.toString().endsWith(".lhs"))) {
          if (sourceArgs.get(k).endsWith(".hs") || sourceArgs.get(k).endsWith(".lhs")) {
            allResolved = false;
          }
          continue;
        }
        String module = moduleNameOf(resolved);
        if (module == null || module.equals("Main")) {
          seenMain = true;
        } else {
          seenNonMain = true;
        }
      }
      if (allResolved && seenNonMain && !seenMain) {
        return noMainOutputError();
      }
    }
    for (int k = 0; k < sourceArgs.size(); k++) {
      if (k == entryIndex) {
        continue;
      }
      if (resolvedSources.get(k) == null) {
        if (makeSeen) {
          return missingTargetError(sourceArgs.get(k));
        }
        return usageError("need one existing .hs file, got: " + sourceArgs.get(k));
      }
      // W273/W277-s4d: an existing `.c` operand is a C companion target
      // (the ffi/should_fail UnsafeReenter shape: `ghc UnsafeReenter.hs
      // UnsafeReenterC.c -o UnsafeReenter`), and an existing `.h` is
      // its header companion (copied beside the test `.hs` by the
      // testsuite), never a second Haskell source. Both ride
      // typed-order with the redundant spellings so the frontend owns
      // its target diagnostic instead of this driver's usage banner;
      // the spelling is rewritten cwd-relative when only an `-I` root
      // resolved it, so downstream staging re-resolves the same file.
      // A missing companion stays the usage error above (fail closed,
      // no invented GHC wording).
      if (NativeAssets.isNativeAssetSpelling(sourceArgs.get(k))) {
        extraSourceSpellings.add(rewrittenSpelling(
            cwd, sourceArgs.get(k), resolvedSources.get(k)));
        continue;
      }
      if (!resolvedSources.get(k).equals(entryPath)) {
        if (fileMode || !(resolvedSources.get(k).toString().endsWith(".hs")
            || resolvedSources.get(k).toString().endsWith(".lhs"))) {
          return usageError("only one source file is supported, got: " + sourceArgs.get(k));
        }
        extraSourceSpellings.add(rewrittenSpelling(cwd, sourceArgs.get(k), resolvedSources.get(k)));
        continue;
      }
      extraSourceSpellings.add(sourceArgs.get(k));
    }
    source = rewrittenSpelling(
        cwd, sourceArgs.get(entryIndex), resolvedSources.get(entryIndex));
    java.nio.file.Path src = resolvedSources.get(entryIndex);
    if (src == null || !java.nio.file.Files.isRegularFile(src)) {
      return usageError("need one existing .hs file, got: " + source);
    }
    String jarName = output != null ? output : stemJarName(src.getFileName().toString());
    java.nio.file.Path out = cwd.resolve(jarName).toAbsolutePath();
    // CLI-side identity refusal before any discovery or staging (the
    // pipeline re-checks with isSameFile for alias coverage). Every
    // forwarded root is covered, so `-o` naming any entry file refuses
    // instead of atomically replacing a Haskell source.
    if (src.toAbsolutePath().normalize().equals(out.normalize())) {
      return usageError("output is the source file (" + src + "); refusing to overwrite it");
    }
    for (String extra : extraSourceSpellings) {
      java.nio.file.Path extraResolved = resolveSourceOperand(cwd, extra);
      if (extraResolved != null
          && extraResolved.toAbsolutePath().normalize().equals(out.normalize())) {
        return usageError(
            "output is the source file (" + extraResolved + "); refusing to overwrite it");
      }
    }
    if (compileOnly && prune) {
      return usageError("-c cannot be combined with --prune-metadata");
    }
    if (makeSeen && output == null) {
      compileOnly = true;
    }
    // W275: a provably bad -odir/-hidir/-stubdir (an existing ancestor
    // or the path itself is a regular file) refuses here with stock
    // GHC's exact lines, before any discovery or frontend staging can
    // mask them behind this driver's own refusal. Missing directories
    // are created by GHC and never refused here; a -package flag keeps
    // the frontend's package-first ordering (see badOutputDirRefusal).
    {
      int badDir = badOutputDirRefusal(extraFrontendArgs, src);
      if (badDir != 0) {
        return badDir;
      }
    }
    // Pragma-leveled modules settle the tuning default (see Note
    // [Pragma-leveled modules opt out of additive frontend tuning]):
    // every resolved request root is scanned, so an explicit level
    // pragma in any of them withholds the additive flags. Operator
    // intent (--frontend-cotune/--no-frontend-cotune, env) still wins
    // inside resolveFrontendCotune; scan failures fail open.
    boolean frontendCotune = resolveFrontendCotune(
        frontendCotuneOpt, opt, hasExplicitOptLevelPragma(resolvedSources));
    Request request;
    try {
      request = new Request(source, cwd, out, opt,
          Duration.ofMillis((long) (timeoutS * 1000)), timings, prune, frontendCotune,
          compileOnly, verbose, verbosityExplicit, extraFrontendArgs, extraSourceSpellings);
    } catch (IllegalArgumentException e) {
      return usageError(e.getMessage());
    }
    Result result = compileScoped(request, extraFrontendArgs);
    if (timings && !result.timingsNanos().isEmpty()) {
      result.timingsNanos().forEach(
          (phase, nanos) -> System.err.println("timings: " + phase + " " + nanos + "ns"));
    }
    switch (result.status()) {
      case OK:
        // Quiet by default: success prints nothing (the SHA stays in the
        // result and the timings record, never on stdout). Under -v GHC's
        // own progress already printed via the frontend's verbatim output.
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
          + "       [--pkg-cas-dir DIR] [--frontend-cotune|--no-frontend-cotune] Main.hs\n"
      + "       (or a bare module top, the ghc --make shape: Top beside Top.hs;\n"
      + "       Top1 [Top2 ...] builds the union of its roots)\n"
          + "  Compile Haskell source to an executable JAR (target jvm-unknown-java25).\n"
          + "  -c (or -fno-link) compiles only: .hs -> .jstg -> .class plus\n"
          + "  Loader.check, with no :Main.main entry, no Main-pruning, and no\n"
          + "  fat-JAR packaging; the thin compiler jar is the output.\n"
          + "  -v (or -v1+) prints driver chatter plus GHC's own progress;\n"
          + "  the default is quiet like ghc (single-module silent,\n"
          + "  multi-module [i of n] progress), and a frontend failure\n"
          + "  forwards the frontend's exact\n"
          + "  stdout/stderr verbatim. A second positional spelling resolving\n"
          + "  to the same file rides along so GHC reports the duplicate;\n"
          + "  distinct files stay a usage error. An existing `.c` companion\n"
          + "  operand rides along as a frontend target, never a usage error.\n"
          + "  GHC-namespaced flags (-d, -f, -W, -X single tokens), boolean\n"
          + "  -w/-cpp/-haddock/-no-hs-main/-static/-hide-all-packages/\n"
          + "  -prof/-px/-single-threaded/-keep-o-files/-no-keep-o-files,\n"
          + "  joined -D/-U/-I/-i/-hisuf/-hcsuf/-hiesuf and lone -I/-i/-D/-U/-RTS, -v<n>,\n"
          + "  value-taking -package/-package-db/-main-is/-with-rtsopts/\n"
          + "  -outputdir/-odir/-hidir/-stubdir/-dumpdir/-ohi/-fplugin/\n"
          + "  -dinline-check/-optc/...\n"
          + "  (with values, plus =-joined spellings), +RTS...-RTS,\n"
          + "  -rtsopts/-rtsopts=, -j/-j<n> (normalized to -j1 except\n"
          + "  invalid -j0), -m machine flags, and -g/-g<n> are forwarded\n"
          + "  verbatim to the frontend, which validates them; any other\n"
          + "  unknown option fails closed with GHC's unrecognised-flag\n"
          + "  banner (exit 1).\n"
          + "  Profiling: -prof arms .prof attribution, -px arms -xc\n"
          + "  exception traces, -fprof-auto* arms per-binding scc codegen\n"
          + "  attribution, -fno-prof* disarms last-wins, and\n"
          + "  +RTS -p/-xc/-po ride in the RTS bracket (mapped onto\n"
          + "  -Dghcjvm.rts.prof/-Dghcjvm.rts.xc at launch). Invalid -p...\n"
          + "  spellings and malformed +RTS brackets fail closed with\n"
          + "  exit 2.\n"
          + "  --pkg-cas-dir DIR (or GHC_JVM_PKG_CAS_DIR=DIR) enables the\n"
          + "  content-addressed program cache: a verified cache hit skips\n"
          + "  the compiler subprocess with byte-identical outputs, an\n"
          + "  edited import deterministically misses, and a corrupt entry\n"
          + "  fails closed. -fforce-recomp bypasses lookup for that build\n"
          + "  while still repopulating the entry. Unset by default.\n"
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

  // Note [W270 GHC-shaped unknown-flag refusals]: GHC itself reports
  // flags absent from its flag table as `ghc: unrecognised flag: X`
  // plus the Usage trailer, exit 1; malformed -O/-v integer suffixes
  // carry the `on the commandline: malformed integer argument in X`
  // wording with no blank line (W274 extends the lane to bad -v
  // suffixes). should_fail goldens pin those bytes, so these sites
  // never print this driver's banner. Every other refusal keeps
  // usageError.
  private static int unknownFlagError(String flag) {
    System.err.println("ghc: unrecognised flag: " + flag);
    // W282: stock GHC appends a did-you-mean block for the bare/-=-joined
    // -x spellings and for -show-all-packages (verified against stock
    // ghc 9.14); joined -xhs and every other spelling stay plain.
    if (flag.equals("-x") || flag.startsWith("-x=")) {
      System.err.println("did you mean one of:\n  -D\n  -F\n  -H");
    } else if (flag.equals("-show-all-packages")) {
      System.err.println("did you mean one of:\n  -hide-all-packages");
    }
    System.err.println();
    System.err.println("Usage: For basic information, try the `--help' option.");
    return 1;
  }

  private static int malformedOptError(String arg) {
    return malformedIntegerError(arg);
  }

  // Note [W274 GHC commandline banners for driver-owned shapes]:
  // stock GHC answers a trailing -o, a malformed -v/-O integer, and
  // an operand-free command line with one-line `ghc:` diagnostics
  // plus the Usage trailer at exit 1 (no blank line, unlike the
  // unrecognised-flag banner above). The driver-owned spellings
  // (--timeout, --pkg-cas-dir, ...) and operand refusals keep the
  // exit 2 driver banner: GHC has no such flags, so no golden pins
  // their wording.
  private static int ghcCommandlineError(String detail) {
    System.err.println("ghc: on the commandline: " + detail);
    System.err.println("Usage: For basic information, try the `--help' option.");
    return 1;
  }

  private static int malformedIntegerError(String arg) {
    return ghcCommandlineError("malformed integer argument in " + arg);
  }

  private static int missingArgumentError(String flag) {
    return ghcCommandlineError("missing argument for flag: " + flag);
  }

  private static int noInputFilesError() {
    System.err.println("ghc: no input files");
    System.err.println("Usage: For basic information, try the `--help' option.");
    return 1;
  }

  /*
   * Note [W275 should_fail driver banner parity]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Stock GHC 9.14 answers `--show-iface` (this driver's query-mode
   * refusal), an empty `-odir=`-style value, a trailing value flag,
   * link mode `-o` with no `Main` target (GHC-95379), and an output
   * directory blocked by a regular file with the exact one-line
   * diagnostics reproduced below (exit 1, no driver banner). The
   * driver owned each spelling before and answered its usage banner
   * (exit 2), an unrecognised-flag banner, or a later pipeline
   * refusal, so should_fail goldens could never match. Real compile
   * failures are untouched: every other refusal keeps its lane, and
   * `-Werror` keeps riding verbatim to the frontend (W274), whose own
   * promotion decides the exit code. A `-package` flag suppresses the
   * bad-directory pre-check because stock GHC reports an unsatisfiable
   * package before it ever stats an output directory.
   */
  /** Stock GHC interface magic (see {@link #showIfaceRefusal}). */
  private static final long IFACE_MAGIC = 33214052L;

  /**
   * The {@code --show-iface} query-mode refusal for one target operand,
   * byte-identical to stock GHC for a missing file, a directory, a
   * sub-4-byte file, and a magic mismatch. A file carrying the real
   * GHC interface magic is refused honestly (exit 2): rendering a GHC
   * {@code .hi} dump is not this driver's lane.
   */
  private static int showIfaceRefusal(String value) {
    java.nio.file.Path path;
    try {
      path = java.nio.file.Path.of(value);
    } catch (RuntimeException e) {
      System.err.println(value + ": withBinaryFile: does not exist (No such file or directory)");
      return 1;
    }
    if (java.nio.file.Files.isDirectory(path)) {
      System.err.println(value + ": withBinaryFile: inappropriate type (is a directory)");
      return 1;
    }
    if (!java.nio.file.Files.isRegularFile(path)) {
      System.err.println(value + ": withBinaryFile: does not exist (No such file or directory)");
      return 1;
    }
    byte[] head = new byte[4];
    int read = 0;
    try (var in = java.nio.file.Files.newInputStream(path)) {
      while (read < head.length && (read += in.read(head, read, head.length - read)) > 0) {
        // Fill the four magic bytes or hit end of file.
      }
    } catch (java.io.IOException e) {
      System.err.println(value + ": withBinaryFile: does not exist (No such file or directory)");
      return 1;
    }
    if (read < head.length) {
      System.err.println("Data.Binary.getPrim: end of file");
      return 1;
    }
    long got = ((head[0] & 0xffL) << 24) | ((head[1] & 0xffL) << 16)
        | ((head[2] & 0xffL) << 8) | (head[3] & 0xffL);
    if (got != IFACE_MAGIC) {
      System.out.println("Magic: Wanted " + IFACE_MAGIC + ",");
      System.out.println("       got    " + got);
      System.err.println("magic number mismatch: old/corrupt interface file? (wanted "
          + IFACE_MAGIC + ", got " + got + ")");
      return 1;
    }
    return usageError("--show-iface on a GHC interface file is not supported by this driver: "
        + value);
  }

  /** Link mode with `-o` but no `Main` target: stock GHC-95379, exit 1. */
  private static int noMainOutputError() {
    System.err.println("<no location info>: error: [GHC-95379]");
    System.err.println("    Output was redirected with -o, but no output will be generated.");
    System.err.println("    There is no module named \u2018Main\u2019.");
    System.err.println();
    return 1;
  }

  /**
   * The module name declared by one source's head, or null when no
   * readable {@code module} header exists (an implicit-Main file).
   * Line-lexical like the pragma scan: the first line whose trimmed
   * form opens with the {@code module} keyword names the module.
   */
  private static String moduleNameOf(Path source) {
    byte[] buffer = new byte[16384];
    int total = 0;
    try (var in = java.nio.file.Files.newInputStream(source)) {
      total = in.readNBytes(buffer, 0, buffer.length);
    } catch (java.io.IOException | RuntimeException e) {
      return null;
    }
    String text = new String(buffer, 0, total, java.nio.charset.StandardCharsets.UTF_8);
    for (String line : text.split("\n", -1)) {
      String trimmed = line.strip();
      // Bird-style literate (.lhs) code lines open with '>'; the module
      // header rides after that prefix (and its optional space).
      if (trimmed.startsWith(">")) {
        trimmed = trimmed.substring(1).strip();
      }
      if (!trimmed.startsWith("module")) {
        continue;
      }
      int k = 6;
      if (k >= trimmed.length()
          || (trimmed.charAt(k) != ' ' && trimmed.charAt(k) != '\t')) {
        continue;
      }
      while (k < trimmed.length() && (trimmed.charAt(k) == ' ' || trimmed.charAt(k) == '\t')) {
        k++;
      }
      int start = k;
      while (k < trimmed.length()) {
        char c = trimmed.charAt(k);
        if (!Character.isLetterOrDigit(c) && c != '_' && c != '.' && c != '\'') {
          break;
        }
        k++;
      }
      return k > start ? trimmed.substring(start, k) : null;
    }
    return null;
  }

  /**
   * Refuses a provably bad {@code -outputdir}/{@code -odir}/
   * {@code -hidir}/{@code -stubdir} (last spelling wins per flag,
   * checked {@code .o}, {@code .hi}, {@code .hie}, stubdir) whose path
   * is blocked by an existing regular file, with stock GHC's exact
   * line and exit 1; returns 0 when every spelling is usable. Skipped
   * entirely when a {@code -package} flag rides (the frontend owns
   * package-first ordering), and when the entry module name cannot be
   * read for the artifact spelling.
   */
  private static int badOutputDirRefusal(java.util.List<String> args, Path entrySource) {
    String outputdir = null;
    String odir = null;
    String hidir = null;
    String stubdir = null;
    for (int k = 0; k < args.size(); k++) {
      String arg = args.get(k);
      if (arg.startsWith("-package")) {
        return 0;
      }
      if (arg.equals("-odir") || arg.equals("-hidir") || arg.equals("-stubdir")
          || arg.equals("-outputdir")) {
        if (k + 1 < args.size()) {
          String value = args.get(++k);
          if (arg.equals("-odir")) {
            odir = value;
          } else if (arg.equals("-hidir")) {
            hidir = value;
          } else if (arg.equals("-stubdir")) {
            stubdir = value;
          } else {
            outputdir = value;
          }
        }
      } else if (arg.startsWith("-odir=") && arg.length() > 6) {
        odir = arg.substring(6);
      } else if (arg.startsWith("-hidir=") && arg.length() > 7) {
        hidir = arg.substring(7);
      } else if (arg.startsWith("-stubdir=") && arg.length() > 9) {
        stubdir = arg.substring(9);
      } else if (arg.startsWith("-outputdir=") && arg.length() > 11) {
        outputdir = arg.substring(11);
      }
    }
    // W276: stock GHC stats artifacts in .o (odir, defaulting to
    // -outputdir), .hi (hidir, defaulting likewise), then .hie (the
    // -outputdir itself) order, and only then creates -stubdir.
    String[][] checks = {
      {odir != null ? odir : outputdir, ".o"},
      {hidir != null ? hidir : outputdir, ".hi"},
      {outputdir, ".hie"},
    };
    for (String[] check : checks) {
      if (check[0] == null) {
        continue;
      }
      String refusal = badDirMessage(check[0], check[1], entrySource);
      if (refusal != null) {
        System.err.println(refusal);
        return 1;
      }
    }
    if (stubdir != null) {
      String refusal = badStubdirMessage(stubdir);
      if (refusal != null) {
        System.err.println(refusal);
        return 1;
      }
    }
    return 0;
  }

  /** The existing ancestor of {@code dir} that is not a directory, or null. */
  private static Path blockingAncestor(Path dirPath) {
    Path ancestor = dirPath;
    while (ancestor != null && !java.nio.file.Files.exists(ancestor)) {
      ancestor = ancestor.getParent();
    }
    if (ancestor == null || java.nio.file.Files.isDirectory(ancestor)) {
      return null;
    }
    return ancestor;
  }

  /** Stock GHC's refusal line for one blocked artifact directory, or null. */
  private static String badDirMessage(String dir, String suffix, Path entrySource) {
    Path dirPath;
    try {
      dirPath = Path.of(dir);
    } catch (RuntimeException e) {
      return null;
    }
    if (blockingAncestor(dirPath) == null) {
      return null;
    }
    String module = moduleNameOf(entrySource);
    if (module == null) {
      return null;
    }
    return dirPath.resolve(module.replace('.', '/') + suffix)
        + ": getModificationTime:getFileStatus: inappropriate type (Not a directory)";
  }

  /** Stock GHC's refusal line for one blocked {@code -stubdir}, or null. */
  private static String badStubdirMessage(String dir) {
    Path dirPath;
    try {
      dirPath = Path.of(dir);
    } catch (RuntimeException e) {
      return null;
    }
    Path ancestor = blockingAncestor(dirPath);
    if (ancestor == null) {
      return null;
    }
    return ancestor.equals(dirPath)
        ? dir + ": createDirectory: already exists (File exists)"
        : dir + ": createDirectory: inappropriate type (Not a directory)";
  }
}
