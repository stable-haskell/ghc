// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.driver;

import ghcjvm.compiler.AssembleExecutable;
import ghcjvm.compiler.Main;
import ghcjvm.compiler.SourceDriver;
import java.io.ByteArrayOutputStream;
import java.io.File;
import java.io.IOException;
import java.io.PrintStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.time.Duration;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;
import java.util.regex.Pattern;
import java.util.stream.IntStream;
import java.util.stream.Stream;

/**
 * Source-build orchestration behind the {@link SourceDriver} facade.
 *
 * <p>Stage order mirrors the reference executable op exactly:
 * install-tree resource discovery, Java 25 probe, frontend export
 * (from the request's invocation directory, absolute owned JSTG and
 * GHC output directories, {@code -i} source parent joined onto one
 * flag, the source by its original spelling), full validation of the
 * snapshotted boot-library documents plus the fresh export through
 * the installed {@code jstg2} lane, JSTG compilation with {@code
 * --require-entry} on the Bouncy Castle classpath, executable
 * assembly with the repo's own native-access flag, optional metadata
 * pruning on the assembled JAR only after full production
 * validation of the unchanged original, and atomic publish. The
 * driver alone publishes: stages write only under owned staging
 * directories and {@link Publish} hashes before the single atomic
 * rename onto the requested output.
 *
 * <p>The compile-only lane ({@code -c} / {@code -fno-link}, like
 * {@code ghc -c}) runs frontend export, fresh-only validation, and
 * JSTG compilation <em>without</em> {@code --require-entry} instead,
 * with the boot-library snapshot as reference-only documents
 * ({@code --ref-doc}: loaded for symbol resolution, {@code Admission},
 * and {@code agree}, but never compiled), then the production loader
 * gate ({@link AssembleExecutable#checkProgramJar}, the same
 * validation the assembly path enforces) over the user-only classes,
 * and publishes the thin compiler jar directly: no {@code :Main.main}
 * entry, no Main-pruning, no fat-JAR packaging.
 *
 * <p>The driver is quiet by default like {@code ghc}: GHC's own
 * progress (printed by the frontend itself when verbose) is the only
 * verbose output, and the frontend runs with {@code -v0} unless
 * verbose. The frontend's exact stdout/stderr forward verbatim on
 * every exit (a failure carries the frontend's own exit code, with zero
 * wrapper framing; a success still prints warnings and dump output,
 * which are diagnostics, not progress). Caller-supplied
 * GHC-namespaced flags ({@code -d}, {@code -f}, {@code -W}, {@code -X})
 * travel verbatim to the frontend.
 *
 * <p>Compilation and assembly reuse the compiler's own entry points
 * ({@code ghcjvm.compiler.Main --require-entry --jar}, {@code
 * ghcjvm.compiler.AssembleExecutable}) as bounded {@code java}
 * subprocesses on the pinned install trees under the build lease
 * ({@code -Xmx4g -XX:ActiveProcessorCount=4}); no JNI, {@code
 * Unsafe}, or private JVM APIs are involved. Inside the resident
 * worker (see {@link #inProcessBuildJvm}) the same tool argv runs
 * in-process through {@code Main.run}/{@code AssembleExecutable.run},
 * skipping the two cold JVM spawns while the {@code requireStage}
 * gates observe identical outcomes. The validator step runs
 * the JVM validator ({@code ghcjvm.validator.Validator}); no Python
 * runs on this path.
 *
 * <p>The driver makes no process-group or supervision claim (see
 * {@link Subprocess}): a timeout ends the direct child only.
 *
 * <p>Driver throughput: document digests stream without heap copies and
 * independent documents hash in parallel in document order (first
 * failure attribution stays deterministic); digests are unchanged.
 * See Note [Driver boot publish throughput] in {@code Resources}.
 */
public final class DriverPipeline {
  /**
   * The default build lease every build JVM runs under: heap 4g plus
   * four CPUs, exactly the reference build-JVM flags (job-1693:
   * sub-JVMs OOM-killed under the old 1g cap). The effective lease
   * honors {@link #BUILD_JVM_HEAP_ENV}; see {@link #buildJvmOpts}.
   */
  public static final List<String> BUILD_JVM_OPTS =
      List.of("-Xmx4g", "-XX:ActiveProcessorCount=4");

  /**
   * Build-JVM heap knob, shared with the testsuite compiler
   * adapter's resident worker spawn and the upstream runner (same
   * name, so one setting bounds every sub-JVM).
   */
  static final String BUILD_JVM_HEAP_ENV = "GHC_JVM_RUNNER_HEAP";

  /** Default heap flag for every build JVM ({@code -Xmx4g}). */
  static final String BUILD_JVM_HEAP_DEFAULT = "-Xmx4g";

  /**
   * Accepted {@code -Xmx} heap shape: digits plus an optional single
   * unit suffix (mirrors the adapter and bench-harness shape).
   */
  static final Pattern BUILD_JVM_HEAP_RE =
      Pattern.compile("-Xmx[0-9]+[kKmMgGtT]?");

  /**
   * Effective heap flag for every build JVM: the explicit {@link
   * #BUILD_JVM_HEAP_ENV} value when set, otherwise {@link
   * #BUILD_JVM_HEAP_DEFAULT}. A malformed explicit value throws
   * {@link IllegalStateException}; {@link #run} converts it to a
   * failed result before any stage spawns, so a corrupt flag never
   * launches an unbounded JVM.
   */
  static String buildJvmHeap() {
    String raw = System.getenv(BUILD_JVM_HEAP_ENV);
    if (raw == null || raw.strip().isEmpty()) {
      return BUILD_JVM_HEAP_DEFAULT;
    }
    String flag = raw.strip();
    if (!BUILD_JVM_HEAP_RE.matcher(flag).matches()) {
      throw new IllegalStateException(
          "build JVM misconfigured: " + BUILD_JVM_HEAP_ENV
              + " must be a plain -Xmx flag, got '" + raw + "'");
    }
    return flag;
  }

  /**
   * Effective build-JVM lease flags: the default {@link
   * #BUILD_JVM_OPTS} pair with the heap slot resolved through {@link
   * #buildJvmHeap}. Non-build-JVM callers ({@link PruneSeam}) keep
   * reading the default constant directly.
   */
  static List<String> buildJvmOpts() {
    return List.of(buildJvmHeap(), "-XX:ActiveProcessorCount=4");
  }

  /** The repo's own assembly flag enabling native access. */
  private static final String NATIVE_ACCESS_FLAG = "--enable-native-access=ALL-UNNAMED";

  /** Probe bound for the Java 25 version check. */
  private static final Duration JAVA_PROBE_TIMEOUT = Duration.ofSeconds(60);

  private DriverPipeline() {}

  /**
   * Runs the full pipeline (or the compile-only lane for {@code -c});
   * build failures become results, never throws.
   * The supported entry point is {@link SourceDriver#compile}.
   *
   * <p>This overload chains the default-on PureTH fast-fail gate
   * first ({@link PureThPhaseHook#hooks()}) with the ambient hooks
   * ({@link DriverPhaseHooks#boundOrNoop}) after it, so impure
   * sources refuse before resource discovery while pure sources
   * observe the ambient hooks exactly as before.
   */
  public static SourceDriver.Result run(SourceDriver.Request request) {
    // Default-on PureTH fast-fail: the hermetic splice gate runs first
    // in every in-JVM lane (resident worker, SourceDriver CLI), so
    // impure entry and sibling sources refuse before resource
    // discovery instead of burning the full pipeline into a timeout.
    // Pure sources pass every gate untouched, and an ambient binding
    // still composes after the gate. See Note [PureTH default-on
    // fast-fail wiring] in {@code PureThPhaseHook}.
    return run(
        request,
        DriverPhaseHooks.chain(
            PureThPhaseHook.hooks(), DriverPhaseHooks.boundOrNoop()));
  }

  /**
   * Runs the full pipeline with explicit phase hooks. Standalone
   * engines (package-cache lookup, hash-notified cache lookup,
   * observation and emission gates) each register their own {@link
   * DriverPhaseHooks} value here instead of editing this driver.
   * Passing {@link DriverPhaseHooks#NOOP} preserves the exact legacy
   * behavior: no stage argv, document bytes, or published artifact
   * changes.
   */
  public static SourceDriver.Result run(SourceDriver.Request request, DriverPhaseHooks hooks) {
    DriverPhaseHooks active = hooks == null ? DriverPhaseHooks.NOOP : hooks;
    Diagnostics diagnostics = new Diagnostics();
    diagnostics.note("request", "source=" + request.sourceSpelling()
        + " extraSources=" + request.extraSourceSpellings()
        + " cwd=" + request.invocationCwd()
        + " out=" + request.output()
        + " opt=" + request.opt()
        + " prune=" + request.prune()
        + " compileOnly=" + request.compileOnly()
        + " verbose=" + request.verbose()
        + " extraFrontendArgs=" + request.extraFrontendArgs());
    // Source/output identity refusal BEFORE discovery, staging, and any
    // stage: publishing would atomically REPLACE_EXISTING the output
    // path, so output==source would destroy the user's Haskell source.
    // Normalized-path equality catches ./ spellings; isSameFile catches
    // case/symlink aliases when the output already exists.
    // As documented in the "Bare multimod tops resolve like GHC targets"
    // note in {@code SourceCompile}: the refusal compares the *resolved* entry
    // file (a bare `ghc --make` top plus `-o` stem names the binary
    // beside `Top.hs`, never the source itself), falling back to the
    // spelling exactly as before when nothing resolves (identify
    // reports that failure below).
    Path sourceSpelled = request.invocationCwd()
        .resolve(request.sourceSpelling()).toAbsolutePath().normalize();
    Path sourceResolved = SourceDriver.resolveSourceOperand(
        request.invocationCwd(), request.sourceSpelling());
    Path sourceAbs = sourceResolved != null
        ? sourceResolved.toAbsolutePath().normalize() : sourceSpelled;
    Path outputAbs = request.output().toAbsolutePath().normalize();
    if (sourceAbs.equals(outputAbs)) {
      return failed(request, diagnostics,
          "output is the source file (" + sourceAbs + "); refusing to overwrite it");
    }
    try {
      if (Files.exists(outputAbs) && Files.isSameFile(sourceAbs, outputAbs)) {
        return failed(request, diagnostics,
            "output aliases the source file (" + sourceAbs + "); refusing to overwrite it");
      }
    } catch (IOException e) {
      return failed(request, diagnostics, "cannot compare source and output: " + message(e));
    }
    // Every forwarded root is covered, not just the entry: publishing
    // would atomically REPLACE_EXISTING the output path, so `-o` naming
    // any `--make`-mode root refuses exactly like the entry itself.
    for (String extraSpelling : request.extraSourceSpellings()) {
      Path extraResolved = SourceDriver.resolveSourceOperand(
          request.invocationCwd(), extraSpelling);
      if (extraResolved == null) {
        return failed(request, diagnostics,
            "cannot resolve source operand: " + extraSpelling);
      }
      Path extraAbs = extraResolved.toAbsolutePath().normalize();
      if (extraAbs.equals(outputAbs)) {
        return failed(request, diagnostics,
            "output is the source file (" + extraAbs + "); refusing to overwrite it");
      }
      try {
        if (Files.exists(outputAbs) && Files.isSameFile(extraAbs, outputAbs)) {
          return failed(request, diagnostics,
              "output aliases the source file (" + extraAbs + "); refusing to overwrite it");
        }
      } catch (IOException e) {
        return failed(request, diagnostics, "cannot compare source and output: " + message(e));
      }
    }
    // Phase-hooks gate 1 (beforeFrontend): runs before resource
    // discovery and staging, so a refusal fails fast without touching
    // the toolchain or the filesystem. A throw fails closed the same
    // way (see checkHook).
    Optional<DriverPhaseHooks.HookRefusal> earlyRefusal = checkHook(
        "beforeFrontend",
        () -> active.beforeFrontend(new DriverPhaseHooks.FrontendStageContext(request)));
    if (earlyRefusal.isPresent()) {
      return refused(request, diagnostics, attributed(earlyRefusal.get()));
    }
    // Every `--make`-mode root observes the same gate under its own
    // spelling: the unmodified gate classifies the request source plus
    // the siblings the oracle compiles with it, so each additional root
    // rides a derived sub-request (same flags, same directory, empty
    // extras) instead of bypassing classification. The first refusal
    // wins; a throw fails closed the same way (see checkHook).
    for (String extraSpelling : request.extraSourceSpellings()) {
      SourceDriver.Request extraRequest;
      try {
        extraRequest = new SourceDriver.Request(
            extraSpelling,
            request.invocationCwd(),
            request.output(),
            request.opt(),
            request.timeout(),
            request.timings(),
            request.prune(),
            request.frontendCotune(),
            request.compileOnly(),
            request.verbose(),
            request.verbosityExplicit(),
            request.extraFrontendArgs(),
            List.of());
      } catch (IllegalArgumentException e) {
        return failed(request, diagnostics, e.getMessage());
      }
      Optional<DriverPhaseHooks.HookRefusal> extraRefusal = checkHook(
          "beforeFrontend",
          () -> active.beforeFrontend(new DriverPhaseHooks.FrontendStageContext(extraRequest)));
      if (extraRefusal.isPresent()) {
        return refused(request, diagnostics, attributed(extraRefusal.get()));
      }
    }
    Resources resources;
    try {
      resources = Resources.discover();
    } catch (IOException | IllegalStateException | IllegalArgumentException e) {
      return failed(request, diagnostics, "resource discovery: " + message(e));
    }
    diagnostics.note("resources", "home=" + resources.installHome()
        + " bootDocs=" + resources.bootDocs().size()
        + " frontend=" + resources.toolHashes().get("frontend"));
    // Optional extra closure (see Note [Extra closure env wiring] in
    // {@code SourceDriver}): resolve fail-closed after discovery, so a
    // half/missing pair or a boot-module clash refuses here instead of
    // surfacing as an unattributed "not in the program" link refusal.
    // The argv builders below re-read the same cached binding, so the
    // compile-only and link lanes consume exactly this resolution.
    Optional<SourceDriver.ExtraClosure> extraClosure;
    try {
      extraClosure = SourceDriver.resolveExtraClosure();
    } catch (IllegalStateException e) {
      return refused(request, diagnostics, e.getMessage());
    }
    if (extraClosure.isPresent()) {
      diagnostics.note("extra-closure", "docs=" + extraClosure.get().docs().size()
          + " jar=" + extraClosure.get().jar());
    }
    try {
      checkJava25(resources);
    } catch (IOException e) {
      return failed(request, diagnostics, message(e));
    }
    // Effective build-JVM lease gate (job-1693): a malformed explicit
    // heap knob fails closed here as a failed result, before any stage
    // spawns, so a corrupt flag can never launch an unbounded JVM.
    String buildHeap;
    try {
      buildHeap = buildJvmHeap();
    } catch (IllegalStateException e) {
      return failed(request, diagnostics, e.getMessage());
    }
    diagnostics.note("build-jvm-heap", buildHeap);
    // w274: the binding resolved above is authoritative for every
    // in-process stage of this compile; the argv builders consume it
    // in preference to re-reading ambient properties/env, so a direct
    // entry (ghcd/resident lanes calling run() without
    // SourceDriver.compile publishing) cannot diverge. Cleared in the
    // finally below. See Note [Extra closure consumption].
    activeClosure = extraClosure.orElse(null);

    Path workStage = null;
    Path publishStage = null;
    Path pruneStage = null;
    try {
      // WO-P1 zero-/tmp cutover (default-on): every intermediate (the
      // fresh JSTG export, the quiet GHC -outputdir scratch, the
      // unverified program jar) lives in an output-adjacent owned
      // stage, never in /tmp, so default builds succeed with a
      // read-only or unwritable TMPDIR and create zero
      // jvm-unknown-java25-* staging directories.
      workStage = Publish.newPublishStage(request.output(), "work");
      publishStage = Publish.newPublishStage(request.output(), "staging");
      diagnostics.note("staging", workStage + " + " + publishStage);

      SourceCompile.Identity identity =
          SourceCompile.identify(request.sourceSpelling(), request.invocationCwd());
      SourceCompile.checkSpelling(identity, diagnostics);

      Path jstgDir = workStage.resolve("jstg");
      // GHC renders -outputdir verbatim in its [i of n] Compiling
      // progress lines, so the spelling follows the frontend verbosity
      // (see Note [Frontend verbosity defaults to the ghc binary] in
      // SourceDriver.Request): explicitly silenced builds keep the
      // owned scratch (rendering is invisible), while default and
      // verbose builds use the invocation directory itself (".",
      // exactly like `ghc --make`), rendering stock-identical relative
      // object paths (testsuite driver:T20030/test2). Scripts parity:
      // scripts/ghc_jvm.py executable_frontend_argv keeps the same rule.
      boolean frontendVerbose = request.frontendVerbose();
      Path ghcDir = frontendVerbose ? Path.of(".") : workStage.resolve("ghc");
      Files.createDirectories(jstgDir);
      Files.createDirectories(ghcDir);
      // No driver progress chatter in any mode: GHC's own [i of n]
      // Compiling lines (printed by the frontend itself at its ghc
      // default, silenced only by an explicit -v0) are the only
      // progress output, so default and verbose builds stay
      // byte-identical to `ghc --make`. Explicitly silenced builds
      // stay silent like `ghc -c -v0`.
      diagnostics.mark("frontend");
      Subprocess.Outcome frontend = Subprocess.run(
          SourceCompile.frontendArgv(
              resources, identity, request.opt(), request.frontendCotune(),
              frontendVerbose, combinedExtraFrontendArgs(request, active),
              request.extraSourceSpellings(), jstgDir, ghcDir),
          request.invocationCwd(),
          request.timeout(),
          frontendEnv(resources));
      diagnostics.done("frontend", "exit " + frontend.exit());
      if (frontend.timedOut() || frontend.overCap() || frontend.readersLingered()) {
        requireStage("frontend", frontend, request.timeout());
      }
      // Verbatim frontend contract (both lanes, every exit): the
      // frontend's exact stdout/stderr reach the caller unframed. On
      // failure the driver's status is the frontend's own exit code
      // (zero `failed: ...` wrapper framing); on success diagnostics
      // (warnings, dump output) print exactly like `ghc -c`. There is
      // no driver progress chatter in any mode: GHC's own progress
      // (printed by the frontend when verbose) is the only one.
      forwardVerbatim(frontend);
      if (frontend.exit() != 0) {
        return frontendFailed(request, diagnostics, frontend.exit());
      }
      List<Path> freshDocs = collectDocuments(jstgDir);
      if (freshDocs.isEmpty()) {
        // Typecheck-only outcome (effective -fno-code, from argv or an
        // OPTIONS_GHC pragma; see Note [No-code backend is typecheck-only
        // success] in frontend/app/Main.hs): the frontend typechecked
        // successfully and, exactly like `ghc -fno-code`, emitted no
        // documents. There is nothing to validate, compile, or publish,
        // so frontend success (rc 0, diagnostics forwarded verbatim above
        // for oracle matching) is the whole result. The CLI maps OK to a
        // quiet exit 0 with no artifact.
        return new SourceDriver.Result(
            SourceDriver.Status.OK,
            null,
            null,
            "typecheck only: frontend produced no JSTG document",
            request.timings() ? diagnostics.timings() : Map.of(),
            0);
      }

      List<Path> bootDocs = bootPaths(resources);

      // Phase-hooks gates 2 and 3 (transformJstgJson, onMstgSccHash):
      // one pass per fresh document in sorted order. Rewrites land
      // first, then the driver hashes the resulting bytes and reports
      // each hash, so cache lookup observes exactly what the compiler
      // is about to compile. Any refusal or throw fails closed.
      for (Path document : freshDocs) {
        Path current = document;
        Optional<DriverPhaseHooks.HookRefusal> transformRefusal = checkHook(
            "transformJstgJson",
            () -> active.transformJstgJson(current,
                new DriverPhaseHooks.JstgStageContext(jstgDir, freshDocs)));
        if (transformRefusal.isPresent()) {
          return refused(request, diagnostics, attributed(transformRefusal.get()));
        }
      }
      List<String> freshHashes;
      try {
        freshHashes = hashDocuments(freshDocs);
      } catch (IOException | RuntimeException e) {
        return failed(request, diagnostics, "cannot hash fresh documents: " + message(e));
      }
      for (int i = 0; i < freshDocs.size(); i++) {
        Path current = freshDocs.get(i);
        String currentHash = freshHashes.get(i);
        Optional<DriverPhaseHooks.HookRefusal> hashRefusal = checkHook(
            "onMstgSccHash", () -> active.onMstgSccHash(currentHash, current));
        if (hashRefusal.isPresent()) {
          return refused(request, diagnostics, attributed(hashRefusal.get()));
        }
      }

      if (request.compileOnly()) {
        // Compile-only lane (-c, like ghc -c): .hs -> .jstg -> .class
        // plus Loader.check, with no :Main.main entry requirement, no
        // Main-pruning, and no fat-JAR packaging. FIX-CLI3-FAST-C: only
        // the fresh export is validated (Validation.validateFresh) and
        // only the fresh documents compile (positional); the boot
        // snapshot travels as reference-only documents (--ref-doc) for
        // symbol resolution, Admission, and agree — never Codegen — so
        // the output JAR holds exactly the user modules. The compiler
        // writes the thin classes jar straight into the
        // output-filesystem stage so the final publish stays an atomic
        // rename.
        List<Path> userDocs;
        try {
          userDocs =
              Validation.validateFresh(resources, bootDocs, freshDocs, diagnostics, request.timeout());
        } catch (Validation.RefusedException e) {
          diagnostics.note("refused", e.getMessage());
          return refused(request, diagnostics, e.getMessage());
        }
        Path staged = publishStage.resolve("out.jar");
        // WO-P1 default-on program cache (explicit --pkg-cas-dir /
        // GHC_JVM_PKG_CAS_DIR overrides, output-adjacent
        // .ghcjvm-pkg-cas by default): a verified hit restores the
        // exact compiler output and skips the compiler subprocess;
        // the loader check, publish gate, and publish below still run
        // over the restored bytes.
        // The program-cache key binds fresh bytes plus the boot snapshot
        // only, never the extra-closure documents, so a closure-backed
        // compile bypasses the cache exactly like the bound archive lane.
        PkgCasReady pkgCasReady = extraClosure.isPresent()
            ? new PkgCasReady(null, null)
            : pkgCasBefore(request, resources, userDocs, diagnostics);
        if (pkgCasReady.failure() != null) {
          return failed(request, diagnostics, pkgCasReady.failure());
        }
        PkgCasAttempt pkgCas = pkgCasReady.attempt();
        if (pkgCas != null && pkgCas.hit().isPresent()) {
          pkgCasRestore(pkgCas, staged, request, diagnostics);
        } else {
          diagnostics.mark("compiler");
          Subprocess.Outcome compiledOnly = withJstgOptSpec(request.opt(),
              () -> inProcessBuildJvm()
              ? runCompilerInProcess(
                  compileToolArgv(staged, userDocs, bootDocs, false),
                  resources)
              : Subprocess.run(
                  compileArgv(resources, staged, userDocs, bootDocs, false,
                      compileJvmArgs(request, active)),
                  resources.installHome(),
                  request.timeout(),
                  Map.of()));
          diagnostics.done("compiler", "exit " + compiledOnly.exit());
          requireStage("compiler", compiledOnly, request.timeout());
          String storeFailure = pkgCasStore(pkgCas, staged, request, diagnostics);
          if (storeFailure != null) {
            return failed(request, diagnostics, storeFailure);
          }
        }
        diagnostics.mark("loader-check");
        try {
          AssembleExecutable.checkProgramJar(staged);
        } catch (IOException e) {
          return failed(request, diagnostics, "loader check: " + message(e));
        }
        diagnostics.done("loader-check", "ok");
        // Phase-hooks gate 4 (beforePublishJar): the emission gate
        // observes the exact staged candidate; a refusal or throw
        // publishes nothing (see checkPublish).
        Optional<DriverPhaseHooks.HookRefusal> onlyPublishRefusal =
            checkPublish(active, staged, request);
        if (onlyPublishRefusal.isPresent()) {
          return refused(request, diagnostics, attributed(onlyPublishRefusal.get()));
        }
        String onlySha = Publish.publish(staged, publishStage, request.output().toAbsolutePath());
        publishStage = null;
        diagnostics.note("publish", request.output() + " sha256=" + onlySha);
        return ok(request, diagnostics, onlySha);
      }

      Path programJar = workStage.resolve("program.jar");
      // See Note [Bound boot archive reuse] in {@code BootArchive}:
      // when the install tree ships a bound prebuilt boot archive,
      // the link lane compiles only the fresh user documents (the
      // boot snapshot travels as reference-only documents, exactly
      // like the compile-only lane) and the assembly merges the
      // prebuilt boot classes. Discovery runs before validation so
      // the bound lane can skip re-validating the immutable
      // snapshot (fresh documents only, drift gate kept) instead of
      // paying the full snapshot schema pass on every executable
      // build; the unbound lane keeps the legacy full validation.
      // Otherwise the ordinary compile owns the boot documents
      // itself (all positional), preserving the exact legacy
      // behavior and artifact.
      Optional<Path> bootArchive = BootArchive.discover(resources);
      List<Path> userDocs;
      List<Path> linkRefDocs;
      List<Path> bootPrograms;
      if (bootArchive.isPresent()) {
        try {
          userDocs =
              Validation.validateFresh(resources, bootDocs, freshDocs, diagnostics, request.timeout());
        } catch (Validation.RefusedException e) {
          diagnostics.note("refused", e.getMessage());
          return refused(request, diagnostics, e.getMessage());
        }
        linkRefDocs = bootDocs;
        bootPrograms = List.of(bootArchive.get());
        diagnostics.note("boot-archive",
            "reusing bound boot archive " + bootArchive.get());
      } else {
        List<Path> allDocs;
        try {
          allDocs = Validation.validateAll(resources, bootDocs, freshDocs, diagnostics, request.timeout());
        } catch (Validation.RefusedException e) {
          diagnostics.note("refused", e.getMessage());
          return refused(request, diagnostics, e.getMessage());
        }
        userDocs = allDocs;
        linkRefDocs = List.of();
        bootPrograms = List.of();
        diagnostics.note("boot-archive",
            "absent or unbound; ordinary compile owns boot docs");
      }
      // WO-P1 default-on program cache on the link lane too: a
      // verified hit restores the exact compiler output; assembly
      // still runs over the restored bytes, so the final artifact is
      // unchanged. The cache is bypassed on the bound archive lane:
      // the cached program jar shape differs by lane (thin
      // user-only jars on the archive lane versus full snapshot
      // jars on the legacy lane) while the cache key binds fresh
      // bytes plus the snapshot only, so a shared entry would
      // restore the wrong shape (duplicate boot classes merged with
      // the archive, or missing boot classes without it). Compiling
      // the thin user program costs under a second; correctness
      // first. See Note [Bound boot archive reuse] in {@code
      // BootArchive}.
      PkgCasAttempt linkCache;
      if (bootArchive.isPresent()) {
        diagnostics.note("pkg-cas",
            "bypassed on bound archive lane (thin program jar)");
        linkCache = null;
      } else if (extraClosure.isPresent()) {
        diagnostics.note("pkg-cas",
            "bypassed with extra closure (cache key excludes closure docs)");
        linkCache = null;
      } else {
        PkgCasReady linkPkgCas = pkgCasBefore(request, resources, freshDocs, diagnostics);
        if (linkPkgCas.failure() != null) {
          return failed(request, diagnostics, linkPkgCas.failure());
        }
        linkCache = linkPkgCas.attempt();
      }
      if (linkCache != null && linkCache.hit().isPresent()) {
        pkgCasRestore(linkCache, programJar, request, diagnostics);
      } else {
        diagnostics.mark("compiler");
        Subprocess.Outcome compiled = withJstgOptSpec(request.opt(),
            () -> inProcessBuildJvm()
            ? runCompilerInProcess(
                compileToolArgv(programJar, userDocs, linkRefDocs, true),
                resources)
            : Subprocess.run(
                compileArgv(resources, programJar, userDocs, linkRefDocs, true,
                    compileJvmArgs(request, active)),
                resources.installHome(),
                request.timeout(),
                Map.of()));
        diagnostics.done("compiler", "exit " + compiled.exit());
        requireStage("compiler", compiled, request.timeout());
        String storeFailure = pkgCasStore(linkCache, programJar, request, diagnostics);
        if (storeFailure != null) {
          return failed(request, diagnostics, storeFailure);
        }
      }

      Path building = publishStage.resolve("out.jar");
      // No driver progress chatter here either (see the frontend step):
      // GHC's own progress is the only verbose output.
      diagnostics.mark("assembly");
      Subprocess.Outcome assembly = inProcessBuildJvm()
          ? runAssemblyInProcess(
              assembleToolArgv(resources, programJar, building, bootPrograms), resources)
          : Subprocess.run(
              assembleArgv(resources, programJar, building, bootPrograms),
              resources.installHome(),
              request.timeout(),
              Map.of());
      diagnostics.done("assembly", "exit " + assembly.exit());
      requireStage("assembly", assembly, request.timeout());

      Path staged = building;
      Path stagedDir = publishStage;
      if (request.prune()) {
        String attested = PruneSeam.validateOriginal(resources, building, diagnostics, request.timeout());
        pruneStage = Publish.newPublishStage(request.output(), "prune");
        Path prunedOut = pruneStage.resolve("out.jar");
        diagnostics.mark("prune");
        diagnostics.note("prune", "transforming attested original");
        try {
          staged = PruneSeam.pruneToStage(building, attested, prunedOut, diagnostics);
        } catch (Pruner.RefusedException e) {
          diagnostics.note("refused", e.getMessage());
          return refused(request, diagnostics, e.getMessage());
        } finally {
          diagnostics.done("prune", "staged " + prunedOut.getFileName());
        }
        stagedDir = pruneStage;
      }

      // Phase-hooks gate 4 (beforePublishJar): same emission gate on
      // the link lane (pruned or assembled candidate alike).
      Optional<DriverPhaseHooks.HookRefusal> publishRefusal =
          checkPublish(active, staged, request);
      if (publishRefusal.isPresent()) {
        return refused(request, diagnostics, attributed(publishRefusal.get()));
      }
      String sha = Publish.publish(staged, stagedDir, request.output().toAbsolutePath());
      if (stagedDir == publishStage) {
        publishStage = null;
      } else {
        pruneStage = null;
      }
      diagnostics.note("publish", request.output() + " sha256=" + sha);
      return ok(request, diagnostics, sha);
    } catch (IOException e) {
      return failed(request, diagnostics, message(e));
    } finally {
      if (workStage != null) {
        Publish.deleteTree(workStage);
        noteRemains(diagnostics, "work stage", workStage);
      }
      if (publishStage != null) {
        Publish.deleteTree(publishStage);
        noteRemains(diagnostics, "publish stage", publishStage);
      }
      if (pruneStage != null) {
        Publish.deleteTree(pruneStage);
        noteRemains(diagnostics, "prune stage", pruneStage);
      }
      activeClosure = null;
      diagnostics.emit(request.timings(), System.err);
    }
  }

  /**
   * Refuses every JDK that is not the pinned Java 25 profile: the
   * version probe must exit 0 and its first output line must name
   * major 25. Substring matching is not used.
   */
  private static void checkJava25(Resources resources) throws IOException {
    Subprocess.Outcome probe = Subprocess.run(
        List.of(resources.javaExe().toString(), "-version"),
        resources.installHome(),
        JAVA_PROBE_TIMEOUT,
        Map.of());
    String combined = (probe.stdout() == null ? "" : probe.stdout())
        + "\n"
        + (probe.stderr() == null ? "" : probe.stderr());
    String first = "";
    for (String line : combined.split("\n")) {
      if (!line.isBlank()) {
        first = line.strip();
        break;
      }
    }
    if (probe.timedOut() || probe.exit() != 0) {
      throw new IOException(resources.javaExe()
          + " -version failed (exit " + probe.exit() + "); refusing this JDK");
    }
    if (!first.matches(".*version \"25(?:[.\"]|$).*")) {
      throw new IOException("requires Java 25 (got: "
          + (first.isEmpty() ? "no version output" : first) + "); refusing other JDKs");
    }
  }

  /**
   * The frontend step's environment: sanitized, with the recorded
   * pinned tool roots prepended to {@code PATH} so a bare tool name
   * resolves to the declared toolchain even under a minimal ambient
   * {@code PATH}.
   */
  static Map<String, String> frontendEnv(Resources resources) {
    String recorded = String.join(File.pathSeparator, resources.frontendToolsDirs());
    String prior = Subprocess.sanitizedBase().get("PATH");
    String value = prior == null || prior.isEmpty()
        ? recorded
        : recorded + File.pathSeparator + prior;
    return Map.of("PATH", value);
  }

  /** Boot-library snapshot paths in index order. */
  private static List<Path> bootPaths(Resources resources) {
    List<Path> paths = new ArrayList<>();
    for (Resources.BootDoc doc : resources.bootDocs()) {
      paths.add(doc.path());
    }
    return List.copyOf(paths);
  }

  /** Exported JSTG documents, sorted for determinism. */
  private static List<Path> collectDocuments(Path jstgDir) throws IOException {
    List<Path> documents = new ArrayList<>();
    try (Stream<Path> entries = Files.list(jstgDir)) {
      for (Path entry : entries.sorted().toList()) {
        if (entry.getFileName().toString().endsWith(".jstg.json")) {
          documents.add(entry);
        }
      }
    }
    return List.copyOf(documents);
  }

  /** One hook invocation for {@link #checkHook}. */
  interface HookCall {
    Optional<DriverPhaseHooks.HookRefusal> run();
  }

  /**
   * Runs one hook behind the fail-closed contract: a returned {@link
   * DriverPhaseHooks.HookRefusal} passes through, a {@code null}
   * result refuses (a hook must answer, never stay silent), and any
   * unchecked throw becomes an attributed refusal naming the hook
   * stage. Only the driver publishes, so every path here publishes
   * nothing.
   */
  static Optional<DriverPhaseHooks.HookRefusal> checkHook(String stage, HookCall call) {
    Objects.requireNonNull(stage, "stage");
    Objects.requireNonNull(call, "call");
    try {
      Optional<DriverPhaseHooks.HookRefusal> refusal = call.run();
      if (refusal == null) {
        return Optional.of(
            new DriverPhaseHooks.HookRefusal(stage, "hook returned null; refusing"));
      }
      return refusal;
    } catch (RuntimeException e) {
      return Optional.of(new DriverPhaseHooks.HookRefusal(
          stage, "hook threw " + e.getClass().getSimpleName() + ": " + message(e)));
    }
  }

  /** Attribution carried into {@code REFUSED} results: {@code [stage] reason}. */
  private static String attributed(DriverPhaseHooks.HookRefusal refusal) {
    return "[" + refusal.stage() + "] " + refusal.reason();
  }

  /**
   * The request flags plus hook-injected flags in order. Identity
   * hooks contribute nothing, so the frontend argv stays
   * byte-identical; a throwing or null injector contributes nothing
   * (enforcement lives in the stage gates, which fail closed).
   */
  static List<String> combinedExtraFrontendArgs(
      SourceDriver.Request request, DriverPhaseHooks hooks) {
    List<String> injected;
    try {
      injected = hooks.extraFrontendArgs();
    } catch (RuntimeException e) {
      injected = List.of();
    }
    if (injected == null || injected.isEmpty()) {
      return request.extraFrontendArgs();
    }
    // Exact capacity: the base flags plus the injected ones, with no
    // resizing copy (see the throughput Note in {@code Resources}).
    List<String> combined = new ArrayList<>(
        request.extraFrontendArgs().size() + injected.size());
    combined.addAll(request.extraFrontendArgs());
    combined.addAll(injected);
    return List.copyOf(combined);
  }

  /**
   * SHA-256 over the exact document bytes, in document order. Independent
   * documents hash in parallel through the shared streaming hasher; the
   * ordered rethrow keeps first-failure attribution deterministic and the
   * digests byte-identical. See Note [Driver boot publish throughput]
   * in {@code Resources}.
   */
  static List<String> hashDocuments(List<Path> documents) throws IOException {
    // Algorithm probe first: preserves the exact refusal contract (and
    // message) when SHA-256 is unavailable, before any file is touched.
    try {
      MessageDigest.getInstance("SHA-256");
    } catch (NoSuchAlgorithmException e) {
      throw new IOException("SHA-256 unavailable; refusing to proceed without document hashes", e);
    }
    String[] hashes = new String[documents.size()];
    IOException[] failures = new IOException[documents.size()];
    IntStream.range(0, documents.size()).parallel().forEach(i -> {
      try {
        hashes[i] = Resources.sha256Hex(documents.get(i));
      } catch (IOException e) {
        failures[i] = e;
      }
    });
    for (int i = 0; i < documents.size(); i++) {
      if (failures[i] != null) {
        throw failures[i];
      }
    }
    return List.of(hashes);
  }

  /**
   * The publish gate: observes the exact staged candidate bytes.
   * Refusal or throw publishes nothing; the caller returns {@code
   * REFUSED} before {@link Publish#publish} runs.
   */
  static Optional<DriverPhaseHooks.HookRefusal> checkPublish(
      DriverPhaseHooks hooks, Path staged, SourceDriver.Request request) {
    Objects.requireNonNull(hooks, "hooks");
    Objects.requireNonNull(staged, "staged");
    Objects.requireNonNull(request, "request");
    return checkHook(
        "beforePublishJar",
        () -> hooks.beforePublishJar(
            staged, new DriverPhaseHooks.PublishStageContext(staged, request)));
  }

  /**
   * One Slice 4 program-cache attempt: the resolved directory, the
   * planned entry, and the lookup outcome (empty on a miss or a
   * forced rebuild). Null means the cache is disabled for this build.
   */
  private record PkgCasAttempt(
      Path cacheDir, PkgCasDriverCache.ProgramEntry entry, Optional<byte[]> hit) {}

  /**
   * The outcome of {@link #pkgCasBefore}: a ready attempt, or a
   * failure message when the cache is enabled but unusable. A null
   * attempt with a null failure is the identity opt-out (explicitly
   * blank directory spelling): the build proceeds exactly as without
   * the cache.
   */
  private record PkgCasReady(PkgCasAttempt attempt, String failure) {}

  /**
   * WO-P1 default-on lookup gate. An explicit directory ({@code
   * --pkg-cas-dir} / {@code GHC_JVM_PKG_CAS_DIR}) wins; an explicitly
   * blank spelling is the identity opt-out; when both sides are unset
   * the output-adjacent default ({@link
   * PkgCasDriverCache#defaultCacheDirFor}) owns the pipeline, so plain
   * builds hit without any opt-in flag. Otherwise plans the program
   * entry over the fresh documents and the discovery boot snapshot,
   * then looks it up ({@code -fforce-recomp} skips the lookup and
   * repopulates). Every anomaly becomes a failure message: a corrupt
   * entry fails the build with its attributed stage, and nothing
   * publishes. (See Note [PkgCas Driver Cache] in {@code
   * PkgCasDriverCache}.)
   */
  private static PkgCasReady pkgCasBefore(
      SourceDriver.Request request,
      Resources resources,
      List<Path> freshDocs,
      Diagnostics diagnostics) {
    Optional<Path> explicit = PkgCasDriverCache.resolveCacheDir();
    final Path dir;
    if (explicit.isPresent()) {
      dir = explicit.get();
    } else if (PkgCasDriverCache.isExplicitlyDisabled()) {
      return new PkgCasReady(null, null);
    } else {
      dir = PkgCasDriverCache.defaultCacheDirFor(request.output());
      diagnostics.note("pkg-cas", "default cache dir: " + dir);
    }
    try {
      List<String> extraArgs =
          PkgCasDriverCache.cacheExtraArgs(request.extraFrontendArgs());
      List<String> boots = new ArrayList<>(resources.bootDocs().size());
      for (Resources.BootDoc doc : resources.bootDocs()) {
        boots.add(doc.sha256());
      }
      Collections.sort(boots);
      PkgCasDriverCache.ProgramPlan plan = PkgCasDriverCache.planForDocuments(
          freshDocs, PkgCasModuleCache.JSTG_ABI_CURRENT, request.opt(), extraArgs, boots);
      if (PkgCasDriverCache.isForceRecomp(request.extraFrontendArgs())) {
        diagnostics.note(
            "pkg-cas", "miss (forced): program " + plan.program().keyHex());
        if (request.verbose()) {
          System.out.println("pkg-cas cache miss (forced) " + plan.program().keyHex());
          System.out.flush();
        }
        return new PkgCasReady(
            new PkgCasAttempt(dir, plan.program(), Optional.empty()), null);
      }
      Optional<byte[]> hit =
          PkgCasDriverCache.lookupProgram(dir, plan.program().keyHex());
      diagnostics.note("pkg-cas",
          (hit.isPresent() ? "hit: program " : "miss: program ") + plan.program().keyHex());
      if (request.verbose()) {
        System.out.println(
            "pkg-cas cache " + (hit.isPresent() ? "hit " : "miss ") + plan.program().keyHex());
        System.out.flush();
      }
      return new PkgCasReady(
          new PkgCasAttempt(dir, plan.program(), hit), null);
    } catch (PkgCasModuleCache.CacheCorruptException e) {
      return new PkgCasReady(null, "pkg-cas cache corrupt: " + e.getMessage());
    } catch (IOException | RuntimeException e) {
      return new PkgCasReady(null, "pkg-cas cache: " + message(e));
    }
  }

  /**
   * Restores a verified hit onto the compiler output path. The write
   * itself throws {@link IOException} like any staging failure, which
   * the caller reports as a build failure.
   */
  private static void pkgCasRestore(
      PkgCasAttempt attempt, Path target, SourceDriver.Request request,
      Diagnostics diagnostics) throws IOException {
    byte[] bytes = attempt.hit().orElseThrow(() ->
        new IllegalStateException("pkg-cas restore without a hit (internal error)"));
    Files.write(target, bytes);
    diagnostics.note("pkg-cas",
        "restored: program " + attempt.entry().keyHex() + " (" + bytes.length + " bytes)");
  }

  /**
   * Stores the fresh compiler output under the planned entry. A null
   * attempt is the identity opt-out (nothing to do); a store anomaly
   * becomes a failure message instead of publishing past a suspect
   * cache.
   */
  private static String pkgCasStore(
      PkgCasAttempt attempt, Path builtJar, SourceDriver.Request request,
      Diagnostics diagnostics) {
    if (attempt == null) {
      return null;
    }
    try {
      byte[] bytes = Files.readAllBytes(builtJar);
      PkgCasDriverCache.storeProgram(attempt.cacheDir(), attempt.entry(), bytes);
    } catch (PkgCasModuleCache.CacheCorruptException e) {
      return "pkg-cas cache corrupt: " + e.getMessage();
    } catch (IOException | RuntimeException e) {
      return "pkg-cas cache: " + message(e);
    }
    diagnostics.note("pkg-cas", "stored: program " + attempt.entry().keyHex());
    if (request.verbose()) {
      System.out.println("pkg-cas cache stored " + attempt.entry().keyHex());
      System.out.flush();
    }
    return null;
  }

  /**
   * Forwards a captured stage outcome verbatim: stdout to our stdout,
   * stderr to our stderr, byte-identical and unframed. The only output
   * the driver ever gates behind {@code -v} is its own progress
   * chatter; stage diagnostics (warnings, dumps, errors) always print,
   * exactly like {@code ghc}.
   */
  private static void forwardVerbatim(Subprocess.Outcome outcome) {
    if (outcome.stdout() != null) {
      System.out.print(outcome.stdout());
      System.out.flush();
    }
    if (outcome.stderr() != null) {
      System.err.print(outcome.stderr());
      System.err.flush();
    }
  }

  /**
   * A stage outcome must be a clean exit with complete diagnostics:
   * timeouts, over-cap output, lingered readers, and nonzero exits
   * all fail the build loudly. Capped output is never truncated
   * silently — the pipeline ignores no flag.
   */
  private static void requireStage(String stage, Subprocess.Outcome outcome, Duration timeout)
      throws IOException {
    if (outcome.timedOut()) {
      throw new IOException(stage + " timed out after " + timeout);
    }
    if (outcome.overCap()) {
      throw new IOException(stage + " output passed the cap; refusing on lost diagnostics");
    }
    if (outcome.readersLingered()) {
      throw new IOException(stage + " reader threads lingered; refusing on lost diagnostics");
    }
    if (outcome.exit() != 0) {
      // Demo parity (executable_step relays the FULL stage output to
      // stderr): the failure message carries complete bounded stage
      // diagnostics, never just the last line.
      throw new IOException(stage + " exited " + outcome.exit()
          + "\n--- stderr ---\n" + capped(outcome.stderr(), 16_384)
          + "\n--- stdout ---\n" + cappedTail(outcome.stdout(), 4_096));
    }
  }

  /**
   * {@code java <lease> -cp <compiler>:<rts>:<bcprov>
   * ghcjvm.compiler.Main [--require-entry] [--ref-doc REF...] --jar OUT DOC...}.
   * The compile-only lane ({@code -c}) omits {@code --require-entry} so
   * non-{@code Main} modules compile without an entry record, and passes
   * the boot snapshot as reference-only documents: loaded for symbol
   * resolution, {@code Admission}, and {@code agree}, but never
   * compiled. The link lane passes the bound boot snapshot (or none on
   * the legacy lane); either way extra-closure documents append as
   * further reference documents (see Note [Extra closure consumption]).
   */
  static List<String> compileArgv(
      Resources resources, Path programJar, List<Path> documents, List<Path> refDocs,
      boolean requireEntry) {
    return compileArgv(resources, programJar, documents, refDocs, requireEntry, List.of());
  }

  /**
   * Resident-lane gate: when {@code ghcjvm.driver.inProcessBuildJvm} is
   * {@code true} the driver runs its build-JVM stages (compiler,
   * assembly) in-process instead of spawning a cold {@code java} per
   * request. Only the resident worker
   * ({@code ghcjvm.compiler.driver.ResidentSourceWorker}) sets this at
   * startup; every other entry point leaves it unset and keeps the
   * legacy cold-subprocess route byte-identical.
   *
   * <p>Timeouts stay honest: an overrunning in-process stage has no
   * inner bound of its own; the resident worker's outer per-request
   * bound governs and halts a stale JVM exactly like a stale child,
   * surfacing the same {@code FAIL:COMPILE_TIMEOUT} verdict.
   */
  static final String IN_PROCESS_BUILD_JVM_PROPERTY = "ghcjvm.driver.inProcessBuildJvm";

  static boolean inProcessBuildJvm() {
    return Boolean.parseBoolean(
        System.getProperty(IN_PROCESS_BUILD_JVM_PROPERTY, "false"));
  }

  /**
   * The {@code ghcjvm.compiler.Main} JSTG optimization spec property
   * (see {@code OptSettings.current}): {@code "default"} runs the full
   * eleven-pass pipeline, {@code "none"} returns every document
   * identically with zero passes and zero lint verifications.
   */
  static final String JSTG_OPT_JVM_PROPERTY = "ghcjvm.opt.jstg";

  /**
   * Maps the request's canonical {@code -O} level to the JSTG
   * optimization spec for the compiler stage. {@code -O0} selects
   * {@code "none"}; every other level (including the {@code -O1}
   * default and unknown spellings) keeps {@code "default"}.
   *
   * <p>This mirrors GHC itself ({@code -O0} runs no Core-to-Core
   * pipeline) and the existing frontend co-tuning gate ({@code
   * resolveFrontendCotune} is already off at {@code -O0}): the
   * eleven-pass JSTG pipeline plus its twelve per-document lint
   * verifications are optimization work, so an unoptimized build must
   * not pay them on any of its ~207 immutable boot documents. The
   * passes are semantics-preserving by contract and {@code "none"}
   * returns the identical {@code Doc} (Zero-Pass Byte-Identity), so
   * unoptimized programs keep exact runtime behavior; the self-check
   * is vacuous with zero passes. The CLI only stores normalized
   * levels ({@code -O0}/{@code -O1}/{@code -O2}), so the canonical
   * comparison covers every spelling the parser accepts.
   */
  static String jstgOptSpecFor(String opt) {
    if ("-O0".equals(opt)) {
      return "none";
    }
    return "default";
  }

  /**
   * The effective JSTG spec for one compiler stage: an explicitly set
   * {@code ghcjvm.opt.jstg} system property always wins (operator
   * override), otherwise the request's {@code -O} level decides via
   * {@link #jstgOptSpecFor}. The cold child inherits nothing ambient,
   * so the explicit value is forwarded in argv (see {@link
   * #compileJvmArgs}); the in-process lane observes it directly.
   */
  static String effectiveJstgOptSpec(String opt) {
    String explicit = System.getProperty(JSTG_OPT_JVM_PROPERTY);
    if (explicit != null && !explicit.isEmpty()) {
      return explicit;
    }
    return jstgOptSpecFor(opt);
  }

  /** A compiler-stage thunk (the cold spawn throws like the direct call). */
  private interface CompilerStage {
    Subprocess.Outcome run() throws java.io.IOException;
  }

  /**
   * Runs one compiler stage with the request's JSTG spec in effect on
   * both lanes. The cold child receives the spec through argv (see
   * {@link #compileJvmArgs}); the in-process lane needs the same
   * value ambient, so it is scoped around the call exactly like
   * {@code user.dir} in {@link #runToolInProcess} and restored
   * afterwards. Requests that keep {@code "default"} (or carry an
   * explicit operator setting, which already governs) run untouched.
   * Single-flight like the resident worker itself: one compile task
   * per JVM at a time, so the scoped set cannot leak into a
   * concurrent request; timeouts stay honest (no bound is relaxed).
   */
  private static Subprocess.Outcome withJstgOptSpec(String opt, CompilerStage stage)
      throws java.io.IOException {
    if (!"none".equals(effectiveJstgOptSpec(opt))
        || System.getProperty(JSTG_OPT_JVM_PROPERTY) != null) {
      return stage.run();
    }
    System.setProperty(JSTG_OPT_JVM_PROPERTY, "none");
    try {
      return stage.run();
    } finally {
      System.clearProperty(JSTG_OPT_JVM_PROPERTY);
    }
  }

  /*
   * Note [Extra closure consumption]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * ``{@link SourceDriver#resolveExtraClosure()}`` validates and caches
   * the optional ``GHC_JVM_EXTRA_CLOSURE_*`` pair (properties first, then
   * environment; a blank property opts out). This pipeline is the sole
   * consumer that turns the binding into argv: {@link #compileToolArgv}
   * appends its documents as ``--ref-doc`` after the caller's reference
   * documents on both lanes, and {@link #assembleToolArgv} appends its
   * jar as a further ``--program`` after the bound boot archive, exactly
   * as ``SourceToJar`` and the boot archive are treated. Unset is the
   * legacy byte-identical argv. A half/missing pair throws the resolver's
   * ``IllegalStateException`` naming the variable; {@link #run} resolves
   * once after discovery and converts it to a refusal before any stage,
   * and the program cache is bypassed while a closure is present because
   * its key binds fresh bytes plus the boot snapshot only.
   *
   * <p>w273-s1e multi-unit parity: dedup is canonical (real path when
   * the file exists, else normalized absolute), so on a multi-unit
   * {@code --make} build referencing both the bound boot archive and
   * the closure, a closure document/jar already riding under an
   * aliased boot spelling (symlink, {@code ./}, {@code ..}) emits
   * exactly one {@code --ref-doc} / {@code --program}; first spelling
   * wins and unset-closure argv stays byte-identical.
   *
   * <p>w274-s2b authority: {@link #run} publishes its fail-closed
   * resolution into {@link #activeClosure} for the compile in flight
   * (cleared in its finally), and the builders above honour that
   * binding before ambient re-resolution. Direct-entry lanes (ghcd /
   * resident workers calling ``run`` without the facade publishing
   * properties) therefore feed every stage the one validated pair;
   * builder-only callers keep the ambient resolution unchanged.
   */

  /**
   * Canonical dedup key for one argv path: the real path when the file
   * exists (resolving symlinks, so a boot archive reached through a
   * symlinked install home and the same closure archive named through
   * {@code GHC_JVM_EXTRA_CLOSURE_JAR} count once), else the normalized
   * absolute spelling. Dedup only: emission keeps the first spelling.
   * See Note [Extra closure consumption] (w273-s1e multi-unit parity).
   */
  private static String canonicalKey(Path path) {
    Path normalized = path.toAbsolutePath().normalize();
    try {
      return Files.exists(normalized) ? normalized.toRealPath().toString()
          : normalized.toString();
    } catch (IOException e) {
      return normalized.toString();
    }
  }

  /**
   * The closure binding {@link #run} resolved fail-closed for the
   * compile in flight (null outside a run, or when unconfigured).
   * The argv builders honour it before ambient resolution (w274):
   * direct-entry lanes that call {@code run} without
   * {@code SourceDriver.compile} publishing the properties still feed
   * every stage the one validated pair. Package-private for the
   * triad harness; single-flight like the resident lanes.
   */
  static volatile SourceDriver.ExtraClosure activeClosure;

  /** Extra-closure reference documents for argv (empty when unconfigured). */
  private static List<Path> extraClosureRefDocs() {
    SourceDriver.ExtraClosure active = activeClosure;
    if (active != null) {
      return active.docs();
    }
    return SourceDriver.resolveExtraClosure()
        .map(SourceDriver.ExtraClosure::docs).orElse(List.of());
  }

  /** Extra-closure program jars for argv (empty when unconfigured). */
  private static List<Path> extraClosurePrograms() {
    SourceDriver.ExtraClosure active = activeClosure;
    if (active != null) {
      return List.of(active.jar());
    }
    return SourceDriver.resolveExtraClosure()
        .map(closure -> List.<Path>of(closure.jar())).orElse(List.of());
  }

  /**
   * The compiler tool argv the child {@code java} would receive after
   * its launcher prefix ({@code java}, lease flags, {@code -cp},
   * classpath, {@code ghcjvm.compiler.Main}). The in-process lane runs
   * exactly these args through {@code Main.run}; the subprocess lane
   * prepends the launcher prefix via {@link #compileArgv}.
   */
  static List<String> compileToolArgv(
      Path programJar, List<Path> documents, List<Path> refDocs,
      boolean requireEntry) {
    List<Path> closureDocs = extraClosureRefDocs();
    // Exact capacity: no resizing copy while the argv assembles (see
    // Note [Driver boot publish throughput] in {@code Resources}).
    List<String> argv = new ArrayList<>(
        (requireEntry ? 1 : 0) + 2 * (refDocs.size() + closureDocs.size())
            + 2 + documents.size());
    if (requireEntry) {
      argv.add("--require-entry");
    }
    java.util.Set<String> seenRefDocs = new java.util.HashSet<>();
    for (Path refDoc : refDocs) {
      seenRefDocs.add(canonicalKey(refDoc));
      argv.add("--ref-doc");
      argv.add(refDoc.toAbsolutePath().toString());
    }
    // Extra closure documents ride after the caller's reference docs on
    // both lanes (compile-only boot snapshot and link-lane bound boot
    // or legacy empty set), mirroring ``SourceToJar``: loaded for symbol
    // resolution, never compiled. Canonical dedup (w273-s1e): a closure
    // document already named among the boot ref-docs under an aliased
    // spelling (symlink, ``./``, ``..``) rides once, never twice.
    // See Note [Extra closure consumption].
    for (Path refDoc : closureDocs) {
      if (seenRefDocs.add(canonicalKey(refDoc))) {
        argv.add("--ref-doc");
        argv.add(refDoc.toAbsolutePath().toString());
      }
    }
    argv.add("--jar");
    argv.add(programJar.toAbsolutePath().toString());
    for (Path document : documents) {
      argv.add(document.toAbsolutePath().toString());
    }
    return List.copyOf(argv);
  }

  /**
   * Runs one compiler stage in-process and reports it in the same
   * {@link Subprocess.Outcome} shape the subprocess lane returns, so
   * the {@code requireStage} gates below observe identical inputs.
   * {@code user.dir} is pinned to the install home for the call (the
   * exact cwd a child would see) and restored afterwards; the stage's
   * own stdout/stderr are captured, never mixed into our streams.
   */
  static Subprocess.Outcome runCompilerInProcess(
      List<String> toolArgv, Resources resources) {
    return runToolInProcess(toolArgv, resources, Main::run);
  }

  /**
   * Runs one assembly stage in-process; same {@link Subprocess.Outcome}
   * contract as {@link #runCompilerInProcess}.
   */
  static Subprocess.Outcome runAssemblyInProcess(
      List<String> toolArgv, Resources resources) {
    return runToolInProcess(toolArgv, resources, AssembleExecutable::run);
  }

  /** Shared capture/pin harness for the two in-process build stages. */
  private static Subprocess.Outcome runToolInProcess(
      List<String> toolArgv, Resources resources,
      java.util.function.Function<String[], Integer> tool) {
    PrintStream prevOut = System.out;
    PrintStream prevErr = System.err;
    String prevUserDir = System.getProperty("user.dir");
    ByteArrayOutputStream outBuf = new ByteArrayOutputStream();
    ByteArrayOutputStream errBuf = new ByteArrayOutputStream();
    System.setOut(new PrintStream(outBuf, true, StandardCharsets.UTF_8));
    System.setErr(new PrintStream(errBuf, true, StandardCharsets.UTF_8));
    System.setProperty("user.dir", resources.installHome().toString());
    int exit;
    try {
      exit = tool.apply(toolArgv.toArray(new String[0]));
    } catch (RuntimeException | Error e) {
      StringBuilder failure = new StringBuilder(e.toString()).append('\n');
      for (StackTraceElement frame : e.getStackTrace()) {
        failure.append("    at ").append(frame).append('\n');
        if (failure.length() > 16_384) {
          break;
        }
      }
      return new Subprocess.Outcome(1,
          outBuf.toString(StandardCharsets.UTF_8),
          errBuf.toString(StandardCharsets.UTF_8) + failure, false, false, false);
    } finally {
      System.setOut(prevOut);
      System.setErr(prevErr);
      if (prevUserDir != null) {
        System.setProperty("user.dir", prevUserDir);
      }
    }
    return new Subprocess.Outcome(exit,
        outBuf.toString(StandardCharsets.UTF_8),
        errBuf.toString(StandardCharsets.UTF_8), false, false, false);
  }

  /**
   * Slice-2 profiling: backend build-JVM flags for this request,
   * derived from the request's profiling spellings (see {@link
   * CcsProfPhaseHook#compileJvmArgsFor} plus the Slice-4 scope property
   * {@link CcsProfPhaseHook#compileJvmScopeArgsFor}); empty unless
   * {@code -prof} or {@code -fprof-auto*} was requested, so
   * non-profiling backend argv stays byte-identical.
   */
  static List<String> compileJvmArgs(
      SourceDriver.Request request, DriverPhaseHooks hooks) {
    List<String> combined = combinedExtraFrontendArgs(request, hooks);
    List<String> jvmArgs = CcsProfPhaseHook.compileJvmArgsFor(combined);
    List<String> scopeArgs = CcsProfPhaseHook.compileJvmScopeArgsFor(combined);
    // Exact capacity: no resizing copy (see the throughput Note in
    // {@code Resources}).
    List<String> out = new ArrayList<>(jvmArgs.size() + scopeArgs.size() + 1);
    out.addAll(jvmArgs);
    out.addAll(scopeArgs);
    // The cold child inherits no ambient properties, so a non-default
    // JSTG spec travels as an explicit launcher flag. At -O1/-O2 (and
    // with no explicit override) the spec stays "default" and the
    // argv is byte-identical to the legacy form.
    String spec = effectiveJstgOptSpec(request.opt());
    if (!"default".equals(spec)) {
      out.add("-D" + JSTG_OPT_JVM_PROPERTY + "=" + spec);
    }
    return List.copyOf(out);
  }

  /**
   * Backend compile argv with extra JVM flags (see {@link
   * #compileJvmArgs}); a null list contributes nothing, keeping the
   * legacy argv byte-identical.
   */
  static List<String> compileArgv(
      Resources resources, Path programJar, List<Path> documents, List<Path> refDocs,
      boolean requireEntry, List<String> extraJvmArgs) {
    // Exact capacity without building the tool argv first: 6 for the
    // launcher prefix (java, lease pair, -cp pair, main) plus the tool
    // argv below (1 entry flag, 2 per ref doc, 2 for --jar, 1 per
    // document), so the list never resizes while assembling (see the
    // throughput Note in {@code Resources}).
    List<String> argv = new ArrayList<>(9
        + (extraJvmArgs == null ? 0 : extraJvmArgs.size())
        + 2 * refDocs.size() + documents.size());
    argv.add(resources.javaExe().toString());
    argv.addAll(buildJvmOpts());
    if (extraJvmArgs != null) {
      argv.addAll(extraJvmArgs);
    }
    argv.add("-cp");
    argv.add(PruneSeam.buildClasspath(resources));
    argv.add("ghcjvm.compiler.Main");
    argv.addAll(compileToolArgv(programJar, documents, refDocs, requireEntry));
    return List.copyOf(argv);
  }

  /**
   * The assembly tool argv the child {@code java} would receive after
   * its launcher prefix. The in-process lane runs exactly these args
   * through {@code AssembleExecutable.run}.
   *
   * <p>See Note [Bound boot archive reuse] in {@code BootArchive}:
   * the link lane appends the bound boot archive as a second {@code
   * --program} so prebuilt boot classes merge with the thin user
   * program; the single-program shape stays byte-identical.
   */
  static List<String> assembleToolArgv(
      Resources resources, Path programJar, Path building) {
    return assembleToolArgv(resources, programJar, building, List.of());
  }

  /**
   * Assembly tool argv with additional prebuilt program jars (the
   * bound boot archive): the first {@code --program} carries the
   * entry record, every further one merges classes plus link
   * metadata. An empty list keeps the argv byte-identical to the
   * single-program form above.
   */
  static List<String> assembleToolArgv(
      Resources resources, Path programJar, Path building, List<Path> bootPrograms) {
    List<Path> closurePrograms = extraClosurePrograms();
    // Exact capacity: 2 for the entry program, 2 per prebuilt program,
    // 8 for the four fixed flag/value pairs (see the throughput Note in
    // {@code Resources}).
    List<String> argv = new ArrayList<>(
        12 + 2 * (bootPrograms.size() + closurePrograms.size()));
    argv.add("--program");
    argv.add(programJar.toAbsolutePath().toString());
    // Canonical seen-set (w273-s1e): the thin program jar first, then
    // each boot program; a closure archive naming any already-riding
    // file under an aliased spelling merges once, never twice
    // (duplicate ``--program`` entries merge duplicate classes).
    java.util.Set<String> seenPrograms = new java.util.HashSet<>();
    seenPrograms.add(canonicalKey(programJar));
    for (Path bootProgram : bootPrograms) {
      Path checked = Objects.requireNonNull(bootProgram, "bootPrograms element");
      seenPrograms.add(canonicalKey(checked));
      argv.add("--program");
      argv.add(checked.toAbsolutePath().toString());
    }
    // The prebuilt closure archive merges as a further ``--program``
    // after the bound boot archive, exactly as the boot archive itself
    // rides and mirroring ``SourceToJar``. See Note [Extra closure
    // consumption].
    for (Path closureProgram : closurePrograms) {
      if (seenPrograms.add(canonicalKey(closureProgram))) {
        argv.add("--program");
        argv.add(closureProgram.toAbsolutePath().toString());
      }
    }
    argv.add("--rts");
    argv.add(resources.rtsClasses().toString());
    argv.add("--dep");
    argv.add(resources.bcprovJar().toString());
    argv.add("--native");
    argv.add(resources.nativeDir().toString());
    argv.add("--licenses");
    argv.add(resources.licensesDir().toString());
    argv.add("--out");
    argv.add(building.toAbsolutePath().toString());
    return List.copyOf(argv);
  }

  /**
   * {@code java <native-access> <lease> -cp ... AssembleExecutable
   * --program ... --rts ... --dep ... --native ... --licenses ... --out ...}.
   */
  static List<String> assembleArgv(
      Resources resources, Path programJar, Path building) {
    return assembleArgv(resources, programJar, building, List.of());
  }

  /**
   * Assembly launcher argv with additional prebuilt program jars
   * (see {@link #assembleToolArgv}).
   */
  static List<String> assembleArgv(
      Resources resources, Path programJar, Path building, List<Path> bootPrograms) {
    // Exact capacity without building the tool argv first: 7 for the
    // launcher prefix (java, native-access, lease pair, -cp pair,
    // main) plus the tool argv below, so the list never resizes while
    // assembling (see the throughput Note in {@code Resources}).
    List<String> argv = new ArrayList<>(19 + 2 * bootPrograms.size());
    argv.add(resources.javaExe().toString());
    argv.add(NATIVE_ACCESS_FLAG);
    argv.addAll(buildJvmOpts());
    argv.add("-cp");
    argv.add(PruneSeam.buildClasspath(resources));
    argv.add("ghcjvm.compiler.AssembleExecutable");
    argv.addAll(assembleToolArgv(resources, programJar, building, bootPrograms));
    return List.copyOf(argv);
  }

  /**
   * Stage output for failure messages, bounded with an explicit omission
   * marker: head is kept (errors usually lead), the tail is kept, and the
   * dropped middle is counted, never silently lost.
   */
  private static String capped(String text, int bound) {
    String content = text == null ? "" : text;
    if (content.length() <= bound) {
      return content.isEmpty() ? "(no output)" : content;
    }
    int keep = bound / 2;
    int omitted = content.length() - 2 * keep;
    return content.substring(0, keep)
        + "\n[... " + omitted + " chars omitted ...]\n"
        + content.substring(content.length() - keep);
  }

  /** Bounded tail of stage output (see {@link #capped}). */
  private static String cappedTail(String text, int bound) {
    String content = text == null ? "" : text;
    if (content.length() <= bound) {
      return content.isEmpty() ? "(no output)" : content;
    }
    return "[... " + (content.length() - bound) + " leading chars omitted ...]\n"
        + content.substring(content.length() - bound);
  }

  private static String message(Exception e) {
    return e.getMessage() == null ? e.toString() : e.getMessage();
  }

  /** Notes an owned tree the cleanup pass could not fully remove. */
  private static void noteRemains(Diagnostics diagnostics, String label, Path tree) {
    if (Files.exists(tree)) {
      diagnostics.note("cleanup", "owned " + label + " remains: " + tree);
    } else {
      diagnostics.note("cleanup", "owned " + label + " removed");
    }
  }

  private static SourceDriver.Result ok(
      SourceDriver.Request request, Diagnostics diagnostics, String sha) {
    return new SourceDriver.Result(
        SourceDriver.Status.OK,
        request.output(),
        sha,
        "published " + request.output(),
        request.timings() ? diagnostics.timings() : Map.of(),
        0);
  }

  private static SourceDriver.Result refused(
      SourceDriver.Request request, Diagnostics diagnostics, String reason) {
    return new SourceDriver.Result(
        SourceDriver.Status.REFUSED,
        null,
        null,
        reason,
        request.timings() ? diagnostics.timings() : Map.of(),
        3);
  }

  private static SourceDriver.Result failed(
      SourceDriver.Request request, Diagnostics diagnostics, String reason) {
    return new SourceDriver.Result(
        SourceDriver.Status.FAILED,
        null,
        null,
        reason,
        request.timings() ? diagnostics.timings() : Map.of(),
        1);
  }

  /**
   * A frontend failure: the pipeline already forwarded the frontend's
   * exact stdout/stderr verbatim, so the message stays empty (the CLI
   * prints nothing further) and the outcome carries the frontend's own
   * exit code.
   */
  private static SourceDriver.Result frontendFailed(
      SourceDriver.Request request, Diagnostics diagnostics, int exit) {
    return new SourceDriver.Result(
        SourceDriver.Status.FAILED,
        null,
        null,
        "",
        request.timings() ? diagnostics.timings() : Map.of(),
        exit);
  }
}
