// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.Arena;
import java.lang.foreign.FunctionDescriptor;
import java.lang.foreign.Linker;
import java.lang.foreign.MemoryLayout;
import java.lang.foreign.MemorySegment;
import java.lang.foreign.StructLayout;
import java.lang.foreign.SymbolLookup;
import java.lang.foreign.ValueLayout;
import java.lang.invoke.MethodHandle;
import java.lang.management.ManagementFactory;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.Objects;

/**
 * Launcher-internal genuine-exec re-grant for {@code -Xrs} (Goal 0028 packaging).
 *
 * <p>Why exec, not spawn-and-wait: a supervised child changes the PID, turns a
 * child signal death into an ordinary numeric exit, and leaves the original
 * stock HotSpot parent owning INT/TERM — none of which preserves signal
 * semantics. This helper therefore performs a genuine POSIX {@code execv} of
 * the current JDK {@code java} binary via the public FFM API: the process
 * image is replaced in place (same PID, stdio fds 0/1/2 preserved), so the
 * OS-visible outcome — exit code or death by signal — is exactly the outcome
 * of the {@code -Xrs} image. There is no parent left to forward signals, no
 * wait, no timeout, and nothing to reap: the exec is one atomic syscall.
 *
 * <p>Only {@code -Xrs} motivates the exec. Native access comes from the jar
 * manifest ({@code Enable-Native-Access: ALL-UNNAMED}, the assembler's job),
 * which is already in force before {@code main} runs — no
 * {@code --enable-native-access} flag appears in the exec argv, and the
 * user command stays {@code java -jar}. Sole exception: when the user
 * launched with {@code -XX:AOTCache=} PLUS the exact matching CLI grant
 * {@code --enable-native-access=ALL-UNNAMED}, the grant rides along
 * verbatim (see {@link #execArgv}): HotSpot archives the grant property
 * into the cache at record time and refuses to map the archive when the
 * use-time value differs, and the manifest grant alone arrives too late
 * for that mapping check. A {@code -jar} launch mapping a shared cache
 * stays out of contract (the supported shape is the {@code -cp
 * shared:program} tail, which always carries the CLI grant); the
 * forwarding only preserves a grant the user already gave.
 *
 * <p>Call sequence (the integrator wires this order; this helper documents
 * it): {@link #ensureGrants} FIRST, then {@link NativeAssets} binding, then
 * {@code NativeBootstrap} selection, then unlink. Rationale: the pre-exec
 * image is discarded, so anything created before the exec — extracted
 * assets, process-lifetime pipes, selections — would leak or silently not
 * exist in the final image. The exec'd image carries the marker property
 * plus a real {@code -Xrs} flag, so it continues in process instead of
 * execing again (exactly one exec per launch; no retry loop anywhere,
 * including no hidden one on failure).
 *
 * <p>Marker protocol: MARKER IS NOT PROOF. When the system property {@code
 * ghcjvm.reexec.xrs} is present (any value), this helper still verifies an
 * ACTUAL {@code -Xrs} in the real VM input arguments ({@code
 * RuntimeMXBean.getInputArguments}). Only marker PLUS {@code -Xrs} returns
 * {@link #CONTINUE_IN_PROCESS} (after verifying native access; loud refusal
 * when the manifest/VM grant is broken). A forged marker WITHOUT {@code
 * -Xrs} falls through to the exec path and re-execs exactly once with argv
 * {@code [javaBin, -Xrs, -Dghcjvm.reexec.xrs=true, resourceFlags...,
 * -Dghcjvm.fastRuntime=<val> (only when explicitly set),
 * -jar, selfJar, ...args]} (validating the jar/args first; invalid input
 * refuses loudly). {@code resourceFlags} are the user's allowlisted caps
 * plus lease defaults ({@code -Xmx1g}, {@code -XX:ActiveProcessorCount=4})
 * per dimension the user did not cap. An unmarked image always execs once.
 * Termination: the exec argv ALWAYS adds {@code -Xrs}, so the post-exec
 * image observes {@code -Xrs} and continues; exec failure throws once with
 * errno (no retry, no spawn fallback).
 *
 * <p>Environment is inherited unchanged ({@code execv}, same trust domain as
 * the launcher itself). The old image's JVM shutdown hooks do NOT run across
 * the exec (the VM is replaced, not shut down) — another reason the exec
 * precedes all process-lifetime state. {@code System.out}/{@code System.err}
 * are flushed before the exec so unflushed Java bytes (which live only in
 * the discarded heap) are not lost.
 *
 * <p>Failure semantics: every refusal is a loud {@link IllegalStateException}
 * carrying the exact argv (or the reason validation never reached argv), thrown
 * from the still-alive pre-exec image. Exec failure (the syscall returned)
 * throws once with the captured errno; there is no fallback to spawn (a
 * spawn fallback would silently reintroduce the PID/signal hazard this
 * helper exists to avoid).
 *
 * <p>Visibility: deliberately absent from {@link Loader#RTS_ALLOWLIST}
 * (launcher-internal; guest bytecode must not reach it), pinned by {@code
 * ReexecCheck}.
 */
public final class Reexec {
  private Reexec() {}

  /**
   * Sentinel returned by {@link #ensureGrants} when this image is already the
   * post-exec one (marker present, native access verified): the launcher
   * continues in process. Any other outcome either never returns (exec) or
   * throws.
   */
  public static final int CONTINUE_IN_PROCESS = Integer.MIN_VALUE + 1;

  /** Marker property carried only by the post-exec image. */
  static final String MARKER_PROPERTY = "ghcjvm.reexec.xrs";

  /** Marker flag word placed in the exec argv. */
  static final String MARKER_FLAG = "-Dghcjvm.reexec.xrs=true";

  /**
   * Packaged fast-runtime property (Perf Wave 9-6 Part A): {@link JarMain}
   * enables the pure-performance RTS paths when this property is null
   * (null-implies-true) and preserves any explicit value. The pre-exec
   * image must therefore carry an explicit user selection into the exec'd
   * child, or {@code -Dghcjvm.fastRuntime=false} would be lost and come
   * back as {@code true}.
   */
  static final String FAST_RUNTIME_PROPERTY = "ghcjvm.fastRuntime";

  /** Flag prefix placing an explicit fast-runtime selection on the exec argv. */
  static final String FAST_RUNTIME_FLAG_PREFIX = "-Dghcjvm.fastRuntime=";

  /**
   * Packaged stack-limit/grace properties ({@link JarMain} resolves and
   * validates them pre-exec; {@code -K} slots / {@code -xq} bytes). Only
   * the already-checked numerics handed to the package-private overload
   * are carried, never the raw property string.
   */
  static final String STACK_LIMIT_FLAG_PREFIX = "-Dghcjvm.rts.stackLimit=";
  static final String ALLOC_LIMIT_GRACE_FLAG_PREFIX = "-Dghcjvm.rts.allocLimitGrace=";

  /**
   * Exact CLI native-access grant, forwarded into the exec argv ONLY when
   * an {@code -XX:AOTCache=} flag rides along (see {@link #execArgv}).
   * Package-private for the checks; never public (the surface pin keeps
   * exactly one public member).
   */
  static final String NATIVE_ACCESS_FLAG = "--enable-native-access=ALL-UNNAMED";

  /**
   * Wave 19-5 shared Leyden {@code -XX:AOTCache} environment contract
   * (mirrored by the thin native launcher and the Python cache tooling):
   * {@code GHC_JVM_AOT_CACHE} names the content-hashed shared
   * {@code .aot} file to map, {@code GHC_JVM_NO_AOT=1} disables the AOT
   * dimension outright, and {@code -Dghcjvm.aot=false} is the JVM-flag
   * spelling of the same opt-out.
   */
  static final String AOT_CACHE_ENV = "GHC_JVM_AOT_CACHE";
  static final String AOT_DISABLE_ENV = "GHC_JVM_NO_AOT";
  static final String AOT_PROPERTY = "ghcjvm.aot";

  /**
   * Default caps for the exec'd image (declared runtime lease: heap 1g,
   * CPU 4). Applied per-dimension ONLY when the user selected no cap of
   * their own (see {@link #withDefaultCaps}): a plain {@code java -jar}
   * runs capped without any user flags, and explicit user caps always
   * win (never duplicated or overridden).
   */
  static final String DEFAULT_HEAP_FLAG = "-Xmx1g";
  static final String DEFAULT_CPU_FLAG = "-XX:ActiveProcessorCount=4";
  /**
   * W3-6: HotSpot C2 refuses to compile methods above 8000 bytecodes with the
   * default {@code DontCompileHugeMethods=true}, leaving large generated
   * Haskell module methods in the interpreter. The exec'd child always
   * carries the opt-out (a user-supplied {@code DontCompileHugeMethods} of
   * either polarity wins and suppresses the default).
   *
   * <p>Wave 26B keeps this default as a backstop: committed-on cold-arm
   * outlining splits mega-switch methods below the cliff, so the flag rarely
   * changes behavior anymore, but removing it would regress any module whose
   * dispatch still exceeds the limit.
   */
  static final String HUGE_METHODS_FLAG = "-XX:-DontCompileHugeMethods";
  /**
   * Perf Wave 11-6 (JEP 519, JDK 25 product flag): compact object headers
   * shrink the header from 128 to 64 bits on 64-bit VMs, cutting Haskell
   * closure footprint. The exec'd child always carries the opt-in (a
   * user-supplied {@code UseCompactObjectHeaders} of either polarity wins
   * and suppresses the default, so an explicit {@code
   * -XX:-UseCompactObjectHeaders} opt-out is honored, never overridden).
   */
  static final String COMPACT_HEADERS_FLAG = "-XX:+UseCompactObjectHeaders";

  /*
   * Note [Cold-Start argv-First VM Input Arguments]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The throwaway pre-exec image (plain `java -jar`, no `-Xrs` yet) must
   * learn the current VM's JVM-flag arguments to build the exec argv
   * (resource caps, owned paths, `-Xrs`/grant detection). The legacy path
   * read them all through `ManagementFactory.getRuntimeMXBean()`, whose
   * first touch initializes `java.management` (MBean server, GC beans)
   * for 20-150ms on a cold JVM that is discarded milliseconds later by
   * the exec. The fast path below prefers the raw process argv (pure
   * `java.base`, ~10ms) cut at the first `-jar` token and uses the MXBean
   * only when the argv cannot determine the answer exactly:
   *
   * <ul>
   *   <li>Tool-options injection (`JDK_JAVA_OPTIONS`, `JAVA_TOOL_OPTIONS`,
   *       `_JAVA_OPTIONS`) is invisible in the raw argv but visible to the
   *       MXBean, so any non-blank one forces the MXBean path. Blank or
   *       unset means the launcher received exactly the argv tokens.</li>
   *   <li>Without a `-jar` token (the `-cp ... MainClass` shape) the JVM
   *       flags cannot be separated from the main-class token without
   *       reimplementing launcher grammar, so the MXBean path answers.</li>
   *   <li>With `-jar`, the JVM flags are exactly the tokens before it
   *       (launcher grammar: `java [options] -jar jarfile [args]`), so the
   *       cut is exact — including quirks: a `-cp` value such as `-Xrs`
   *       sits before `-jar` on both paths, and program arguments after
   *       `-jar` are excluded on both paths. A main-class token can never
   *       match a predicate (every accepted shape carries `-`, `=`, or a
   *       suffix no class name may contain), and an unknown boundary falls
   *       back to the MXBean rather than guessing.</li>
   * </ul>
   *
   * No workload-name, symbol, or constant special-casing: the cut is
   * purely positional on the launcher grammar.
   */

  /*
   * Note [Memoized VM Input Arguments]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The throwaway pre-exec image reads the current VM's JVM-flag
   * arguments once per launch decision ({@link #hasXrs}, {@link
   * #selectedResourceFlags}, {@link #selectedPathProperty} twice, {@link
   * #cliGrantPresent}): each call re-queried `ProcessHandle.current()`
   * (a native process-info round trip) plus the tool-options
   * environment. The argv of a running image is immutable, so the first
   * call caches the answer and every later call in the same image reuses
   * the identical (still immutable) list: one native query per image
   * instead of one per decision, with byte-identical values. The MXBean
   * fallback path is unchanged. Deliberately holder-free (a plain static
   * plus a synchronized fill, like the FFM capture holder elsewhere in
   * this class): a nested holder class would be a new class file that
   * minimal launcher/probe jars do not carry.
   */

  /*
   * Note [Sibling AppCDS Archive Auto-Map]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Cold `java -jar` launches pay TWO full JVM bootstraps (the genuine
   * `-Xrs` re-exec is mandatory for signal semantics): every class the
   * launcher and RTS touch loads, verifies, and links twice before any
   * Haskell work runs. Standard JVM Application Class-Data Sharing
   * (`-Xshare:auto`, product since JDK 10) archives those
   * already-verified platform + application classes into a
   * memory-mapped file the JVM maps instead of re-loading: a purely
   * standard, workload-agnostic cold-boot optimization (no symbol or
   * workload special-casing anywhere, INV-QUAL-006).
   *
   * Staging is explicit and out of band: whoever installs the program
   * stages `<stem>.jsa` next to `<stem>.jar` with the SAME JDK that runs
   * it (a single-image training run through the exact shipped launcher
   * path, e.g. `java -Xrs -Dghcjvm.reexec.xrs=true -Xshare:dump
   * -XX:SharedClassListFile=<classes> -XX:SharedArchiveFile=<stem>.jsa
   * -jar <stem>.jar`). The training run MUST carry the exact exec'd-child
   * flag set (the launcher defaults `-Xmx1g -XX:ActiveProcessorCount=4
   * -XX:-DontCompileHugeMethods -XX:+UseCompactObjectHeaders` plus any
   * user caps): the archive records those settings, and `-Xshare:auto`
   * silently runs unshared on any mismatch (observed: a dump without
   * `+UseCompactObjectHeaders` never maps into the compact-headers
   * child). The pre-exec launcher maps nothing itself (its image is
   * discarded by the exec); it only forwards the map flags into the
   * exec'd child via {@link #execArgv}, exactly like the Leyden
   * `-XX:AOTCache` grant forwarding.
   *
   * Fail-open by construction: an absent sibling, a non-regular file, a
   * disabled AOT dimension ({@link #aotDisabled}), or an unreadable path
   * contributes zero flags, so the pinned argv shape is byte-identical
   * without a staged archive. A stale or foreign archive is equally
   * safe: `-Xshare:auto` verifies the archive against the runtime
   * classpath and silently runs unshared on mismatch (never a refusal,
   * never a wrong execution). No new `-Dghcjvm.*` toggle or environment
   * variable: archive presence is the opt-in, file deletion the opt-out.
   */

  /**
   * Frozen libc candidates, delegated to {@link PosixLibcLookup#frozenLibcCandidates}
   * (OS-aware: Darwin libSystem alone; Linux frozen {@code libc.so.6} rows).
   * Selection itself goes through {@link PosixLibcLookup#candidates} (nix fallback
   * on Linux applies there too). See Note [W294 OS-Aware Libc Libm Lookup].
   */
  static final String[] LIBRARY_CANDIDATES = PosixLibcLookup.frozenLibcCandidates();

  /*
   * Note [Lazy FFM Capture Layout]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The `execv` capture layout (and the whole `java.lang.foreign` linker
   * initialization it pulls in, ~60-120ms on a cold JVM) is needed only by
   * {@link #exec}, i.e. only in the throwaway pre-exec image at its last
   * step. Eager static fields would charge that cost to every image that
   * merely loads this class — including the fresh post-exec image, which
   * only reads flags and never execs. {@link #execCapture} builds the
   * layout on the first (and only) `exec` call instead; class
   * initialization of `Reexec` itself stays a pure `java.base`
   * verification with no FFM traffic. Deliberately holder-free (a
   * synchronized accessor over plain statics): a nested holder class
   * would be a new class file that minimal launcher/probe jars do not
   * carry, turning the one genuine `exec` into a `NoClassDefFoundError`.
   */
  private static StructLayout execCaptureLayout;
  private static long execCaptureErrnoOff;

  /**
   * The `execv` capture layout, built once on first use (see Note [Lazy
   * FFM Capture Layout]). Synchronized: it runs at most once per process
   * (the pre-exec image's single genuine exec), so no fast path is needed.
   */
  private static synchronized StructLayout execCapture() {
    if (execCaptureLayout == null) {
      StructLayout layout = Linker.Option.captureStateLayout();
      execCaptureErrnoOff =
          layout.byteOffset(MemoryLayout.PathElement.groupElement("errno"));
      execCaptureLayout = layout;
    }
    return execCaptureLayout;
  }

  /**
   * Ensures the {@code -Xrs} grant, by genuine exec when needed.
   *
   * @param selfJar the launcher jar to exec (integrator-plumbed); must be an
   *     existing regular file, else loud refusal. Ignored ONLY when marker
   *     PLUS a real {@code -Xrs} is observed (then native access is verified
   *     and this returns); a forged marker without {@code -Xrs} validates
   *     and execs like an unmarked image.
   * @param args the original program arguments, forwarded verbatim (no
   *     shell, no joining); must be non-null with no null elements (same
   *     marker-plus-{@code -Xrs} exception as {@code selfJar})
   * @return {@link #CONTINUE_IN_PROCESS} when marker PLUS a real {@code -Xrs}
   *     is observed (native access verified); otherwise this method never
   *     returns — the process image is replaced by {@code [javaBin, -Xrs,
   *     -Dghcjvm.reexec.xrs=true, -jar, selfJar, ...args]}
   * @throws NullPointerException when {@code selfJar} or {@code args} is null
   *     (unless marker plus {@code -Xrs} short-circuits first)
   * @throws IllegalStateException on every other refusal (marker plus {@code
   *     -Xrs} but native access missing, forged/unmarked bad jar/argv,
   *     unresolvable {@code java} binary, libc/execv linkage failure, exec
   *     failure with errno) — always naming the exact argv once argv exists
   */
  public static int ensureGrants(Path selfJar, List<String> args) {
    return ensureGrants(selfJar, args, null, null);
  }

  /**
   * Package-private carry overload (no new public API): {@code JarMain}
   * hands over its already-resolved stack limit / allocation grace, or
   * {@code null} per dimension when that property was not explicitly
   * set, so only a checked numeric rides into the exec'd image and the
   * unset argv shape is unchanged. Out-of-range numerics refuse before
   * the marker check, so even a marked image cannot smuggle one past.
   */
  static int ensureGrants(
      Path selfJar, List<String> args, Long allocLimitGrace, Integer stackLimit) {
    if (allocLimitGrace != null && allocLimitGrace < JarMain.ALLOC_LIMIT_GRACE_BLOCK_BYTES) {
      throw new IllegalStateException(
          "REFUSED: -Dghcjvm.rts.allocLimitGrace must be at least one block (4096 bytes): "
              + allocLimitGrace);
    }
    if (stackLimit != null && stackLimit <= 0) {
      throw new IllegalStateException(
          "REFUSED: -Dghcjvm.rts.stackLimit must be positive: " + stackLimit);
    }
    if (System.getProperty(MARKER_PROPERTY) != null && hasXrs()) {
      if (!Reexec.class.getModule().isNativeAccessEnabled()) {
        throw new IllegalStateException(
            "REFUSED: Reexec marker "
                + MARKER_PROPERTY
                + " plus -Xrs is present but this module has no native access;"
                + " the launcher jar manifest must carry"
                + " 'Enable-Native-Access: ALL-UNNAMED' (manifest/VM broken)");
      }
      return CONTINUE_IN_PROCESS;
    }
    Objects.requireNonNull(selfJar, "REFUSED: Reexec selfJar must not be null");
    Objects.requireNonNull(args, "REFUSED: Reexec args must not be null");
    if (!Files.isRegularFile(selfJar)) {
      throw new IllegalStateException(
          "REFUSED: Reexec selfJar is not an existing regular file: " + selfJar);
    }
    for (String arg : args) {
      if (arg == null) {
        throw new IllegalStateException("REFUSED: Reexec args contains a null element");
      }
    }
    String javaBin = javaBin();
    String trace = System.getProperty("ghcjvm.startup.trace");
    List<String> argv = execArgv(javaBin, selfJar, args,
        selectedResourceFlags(), trace,
        orOwnedTmpDir(selectedPathProperty("java.io.tmpdir"), System.getenv("TMPDIR")),
        selectedPathProperty("user.home"), allocLimitGrace, stackLimit);
    System.out.flush();
    System.err.flush();
    // exec replaces this image and never returns. Persist its local timing
    // checkpoint after user streams are flushed and before the image changes.
    if (trace != null && !trace.isBlank()) {
      StartupTimings.checkpointBeforeExec();
    }
    exec(argv);
    throw new IllegalStateException(
        "REFUSED: Reexec exec returned without replacing the image (unreachable): " + argv);
  }

  /**
   * Memoized per-image VM input arguments. Plain static, no holder class:
   * minimal launcher/probe jars carry only this class.
   * See Note [Memoized VM Input Arguments].
   */
  private static volatile List<String> vmInputArgumentsCache;

  /**
   * The current VM's JVM-flag arguments (see the argv-first note above):
   * the raw process argv cut at the first {@code -jar} when that cut is
   * exact, else the {@code RuntimeMXBean} input arguments exactly as
   * before. Never null; fail-closed (empty) when both sources are
   * unavailable. The answer is memoized per image (see the memoized-argv
   * note above): every call in the same image returns the identical
   * immutable list. Package-private for the checks.
   */
  static List<String> vmInputArguments() {
    List<String> cached = vmInputArgumentsCache;
    if (cached != null) {
      return cached;
    }
    return vmInputArgumentsUncached();
  }

  /** Synchronized fill behind {@link #vmInputArguments} (runs once per image). */
  private static synchronized List<String> vmInputArgumentsUncached() {
    if (vmInputArgumentsCache != null) {
      return vmInputArgumentsCache;
    }
    List<String> computed;
    if (!toolOptionsEnvPresent()) {
      try {
        var arguments = ProcessHandle.current().info().arguments();
        if (arguments.isPresent()) {
          String[] argv = arguments.get();
          for (int i = 0; i < argv.length; i++) {
            if ("-jar".equals(argv[i])) {
              computed = List.of(java.util.Arrays.copyOf(argv, i));
              vmInputArgumentsCache = computed;
              return computed;
            }
          }
        }
      } catch (RuntimeException e) {
        // Process information unavailable: fall through to the MXBean below.
      }
    }
    List<String> inputArgs;
    try {
      inputArgs = ManagementFactory.getRuntimeMXBean().getInputArguments();
    } catch (RuntimeException e) {
      inputArgs = null;
    }
    // W304: defensive immutable copy — the cached list is shared with
    // every caller in this image, so the MXBean's list must not alias it.
    computed = inputArgs == null ? List.of()
        : Collections.unmodifiableList(new ArrayList<>(inputArgs));
    vmInputArgumentsCache = computed;
    return computed;
  }

  /**
   * Standard JVM AppCDS map flags for the exec'd child: {@code
   * -Xshare:auto} plus {@code -XX:SharedArchiveFile=<sibling .jsa>} when
   * {@link #siblingAppCdsArchive} stages one, else empty (the pinned argv
   * shape is then unchanged).
   * See Note [Sibling AppCDS Archive Auto-Map]. Package-private for the checks.
   */
  static List<String> appCdsMapFlags(Path selfJar) {
    Path archive = siblingAppCdsArchive(selfJar);
    if (archive == null) {
      return List.of();
    }
    return List.of("-Xshare:auto", "-XX:SharedArchiveFile=" + archive);
  }

  /**
   * The staged sibling AppCDS archive for {@code selfJar}: {@code
   * <stem>.jsa} next to {@code <stem>.jar} (or {@code <name>.jsa} next to
   * a non-{@code .jar} name), else null when absent, unreadable, not a
   * regular file, or the AOT dimension is disabled.
   * See Note [Sibling AppCDS Archive Auto-Map]. Fail-open, never throws.
   */
  private static Path siblingAppCdsArchive(Path selfJar) {
    if (selfJar == null || aotDisabled()) {
      return null;
    }
    Path abs;
    try {
      abs = selfJar.toAbsolutePath();
    } catch (RuntimeException e) {
      return null;
    }
    Path parent = abs.getParent();
    if (parent == null || abs.getFileName() == null) {
      return null;
    }
    String fileName = abs.getFileName().toString();
    if (fileName.isBlank()) {
      return null;
    }
    String stem = fileName.endsWith(".jar")
        ? fileName.substring(0, fileName.length() - ".jar".length())
        : fileName;
    if (stem.isBlank()) {
      return null;
    }
    Path candidate = parent.resolve(stem + ".jsa");
    try {
      if (!Files.isRegularFile(candidate)) {
        return null;
      }
    } catch (RuntimeException e) {
      return null;
    }
    // Canonicalize (the JVM canonicalizes the `-jar` path the same way,
    // e.g. macOS `/var` vs `/private/var` TMPDIR spellings): the pre-exec
    // and exec'd images then always agree on one flag spelling, and the
    // archive lookup never depends on which symlink spelling launched
    // the program. Falls back to the absolute path when canonicalization
    // itself fails (never throws, never maps a different file).
    try {
      return candidate.toRealPath();
    } catch (java.io.IOException | RuntimeException e) {
      return candidate.toAbsolutePath();
    }
  }

  /**
   * Whether any tool-options environment could inject JVM flags invisible
   * to the raw process argv ({@code JDK_JAVA_OPTIONS}, {@code
   * JAVA_TOOL_OPTIONS}, {@code _JAVA_OPTIONS}). Blank or unset means the
   * launcher received exactly the argv tokens (See Note [Cold-Start
   * argv-First VM Input Arguments]).
   */
  private static boolean toolOptionsEnvPresent() {
    return isNonBlankEnv("JDK_JAVA_OPTIONS")
        || isNonBlankEnv("JAVA_TOOL_OPTIONS")
        || isNonBlankEnv("_JAVA_OPTIONS");
  }

  private static boolean isNonBlankEnv(String name) {
    String value = System.getenv(name);
    return value != null && !value.isBlank();
  }

  /**
   * Whether the REAL current VM was launched with an actual {@code -Xrs}
   * flag, read through {@link #vmInputArguments} (argv-first, MXBean only
   * when the argv cannot determine the answer — see Note [Cold-Start
   * argv-First VM Input Arguments]). The marker property is NOT consulted
   * here: marker != proof (a forged marker without {@code -Xrs} still
   * falls through to the exec path in {@link #ensureGrants}). Fail-closed
   * (false) when both sources are unavailable. Package-private for the
   * checks.
   */
  static boolean hasXrs() {
    for (String arg : vmInputArguments()) {
      if ("-Xrs".equals(arg)) {
        return true;
      }
    }
    return false;
  }

  /**
   * Exec argv begins with the Java binary, {@code -Xrs}, and the verified
   * marker; it then carries reviewed resource flags, selected trace/path
   * properties, an explicit {@code -Dghcjvm.fastRuntime} selection when one
   * is set, the profiling selections ({@code -Dghcjvm.rts.prof},
   * {@code -Dghcjvm.rts.xc}, {@code -Dghcjvm.rts.profOutput}) when set
   * (absent otherwise, so the pinned unset shape is unchanged), the exact
   * CLI native-access grant when (and only when) an {@code -XX:AOTCache=}
   * flag rides along with the grant on this image's command line, and
   * finally {@code -jar, selfJar, ...args}. Package-private:
   * the legacy shape (no resource flags, hence no grant) is pinned by
   * {@code ReexecCheck}; production callers go through {@link
   * #ensureGrants}.
   */
  static List<String> execArgv(String javaBin, Path selfJar, List<String> args) {
    return execArgv(javaBin, selfJar, args, List.of(), null, null, null);
  }

  /** Build the exec argv with only reviewed resource flags and the trace path. */
  static List<String> execArgv(
      String javaBin, Path selfJar, List<String> args,
      List<String> resourceFlags, String tracePath) {
    return execArgv(javaBin, selfJar, args, resourceFlags, tracePath, null, null);
  }

  /** Build the exec argv with reviewed flags and selected owned paths only. */
  static List<String> execArgv(
      String javaBin, Path selfJar, List<String> args,
      List<String> resourceFlags, String tracePath, String javaTmpDir) {
    return execArgv(javaBin, selfJar, args, resourceFlags, tracePath, javaTmpDir, null);
  }

  /** Build exec argv while preserving only the selected owned paths. */
  static List<String> execArgv(
      String javaBin, Path selfJar, List<String> args,
      List<String> resourceFlags, String tracePath, String javaTmpDir, String userHome) {
    return execArgv(javaBin, selfJar, args, resourceFlags, tracePath, javaTmpDir, userHome,
        null, null);
  }

  /**
   * Terminal exec-argv builder: like the overload above, plus the
   * checked packaged stack-limit/grace numerics as {@code -D} flags
   * when non-null (explicitly set and pre-validated by {@code JarMain});
   * null contributes no flag, so the pinned unset shape is unchanged.
   */
  static List<String> execArgv(
      String javaBin, Path selfJar, List<String> args,
      List<String> resourceFlags, String tracePath, String javaTmpDir, String userHome,
      Long allocLimitGrace, Integer stackLimit) {
    // W304: refuse nulls and NUL-bearing words loudly. A NUL in any argv
    // element would silently truncate its C string at execv time, so the
    // child would run with a forged/shortened flag instead of refusing.
    if (javaBin == null || javaBin.isEmpty()) {
      throw new IllegalStateException("REFUSED: Reexec execArgv javaBin must not be null or empty");
    }
    Objects.requireNonNull(selfJar, "REFUSED: Reexec execArgv selfJar must not be null");
    Objects.requireNonNull(args, "REFUSED: Reexec execArgv args must not be null");
    Objects.requireNonNull(resourceFlags, "REFUSED: Reexec execArgv resourceFlags must not be null");
    requireNoNul("javaBin", javaBin);
    requireNoNul("selfJar", selfJar.toAbsolutePath().toString());
    requireNoNul("tracePath", tracePath);
    requireNoNul("javaTmpDir", javaTmpDir);
    requireNoNul("userHome", userHome);
    for (String arg : args) {
      if (arg == null) {
        throw new IllegalStateException("REFUSED: Reexec execArgv args contains a null element");
      }
      requireNoNul("arg", arg);
    }
    List<String> argv = new ArrayList<>(9 + resourceFlags.size() + args.size());
    argv.add(javaBin);
    argv.add("-Xrs");
    argv.add(MARKER_FLAG);
    for (String flag : resourceFlags) {
      if (allowlistedResourceFlag(flag)) argv.add(flag);
    }
    // Leyden grant preservation: when an -XX:AOTCache= flag rides into the
    // exec'd image AND the user launched this image with the exact CLI
    // grant, the grant rides along verbatim (before -jar, with the other
    // JVM flags). HotSpot archives the grant into the cache at record time
    // and reports a property mismatch instead of mapping when the use-time
    // value differs; the manifest grant alone does not satisfy that
    // early mapping check. Exact match only (any other spelling stays
    // dropped, never normalized); without an AOTCache flag nothing is
    // added, so the pinned no-grant-flag shape is unchanged.
    if (aotCacheSelected(resourceFlags) && cliGrantPresent()) {
      argv.add(NATIVE_ACCESS_FLAG);
    }
    // Perf P0 cold-boot: map the staged sibling AppCDS archive (if any)
    // into the exec'd child (See Note [Sibling AppCDS Archive Auto-Map]).
    // Fail-open: absent/invalid/disabled contributes zero flags, so the
    // pinned argv shape is unchanged without a staged archive.
    argv.addAll(appCdsMapFlags(selfJar));
    // See Note [Zero-Javaagent Inner Timing for AOTCache Compatibility].
    // Only the replacement image reaches the timing epilogue. Preserve
    // the boolean opt-in without copying arbitrary VM arguments.
    if (Boolean.getBoolean("ghcjvm.innerTimer")) {
      argv.add("-Dghcjvm.innerTimer=true");
    }
    if (tracePath != null && !tracePath.isBlank()) {
      argv.add("-Dghcjvm.startup.trace=" + tracePath);
    }
    if (javaTmpDir != null && !javaTmpDir.isBlank()) {
      argv.add("-Djava.io.tmpdir=" + javaTmpDir);
    }
    if (userHome != null && !userHome.isBlank()) {
      argv.add("-Duser.home=" + userHome);
    }
    String fastRuntime = selectedFastRuntime();
    if (fastRuntime != null) {
      argv.add(FAST_RUNTIME_FLAG_PREFIX + fastRuntime);
    }
    // Slice 4 (CCS / +RTS -p -xc): the driver maps +RTS -p/-xc/-po onto
    // -Dghcjvm.rts.prof/-Dghcjvm.rts.xc/-Dghcjvm.rts.profOutput at launch,
    // and the RTS gates read those properties at class init. Without
    // forwarding, the exec'd child would lose them and every packaged
    // +RTS -p/-xc run would silently behave unprofiled. Forward each only
    // when it holds a safe single token (mirroring selectedFastRuntime);
    // unset stays unset, so the pinned argv shape is unchanged.
    String rtsProf = selectedSingleToken("ghcjvm.rts.prof");
    if (rtsProf != null) {
      argv.add("-Dghcjvm.rts.prof=" + rtsProf);
    }
    String rtsXc = selectedSingleToken("ghcjvm.rts.xc");
    if (rtsXc != null) {
      argv.add("-Dghcjvm.rts.xc=" + rtsXc);
    }
    String rtsProfOutput = selectedSingleToken("ghcjvm.rts.profOutput");
    if (rtsProfOutput != null) {
      argv.add("-Dghcjvm.rts.profOutput=" + rtsProfOutput);
    }
    // Packaged -K/-xq lane: carry only the checked numerics JarMain
    // resolved pre-exec (never the raw property, never when unset), or
    // the exec'd image would silently fall back to the defaults.
    if (allocLimitGrace != null) {
      argv.add(ALLOC_LIMIT_GRACE_FLAG_PREFIX + allocLimitGrace.longValue());
    }
    if (stackLimit != null) {
      argv.add(STACK_LIMIT_FLAG_PREFIX + stackLimit.intValue());
    }
    argv.add("-jar");
    argv.add(selfJar.toAbsolutePath().toString());
    argv.addAll(args);
    return Collections.unmodifiableList(argv);
  }

  /**
   * Whether any of the resource flags selects a Leyden {@code -XX:AOTCache=}
   * archive. The flags here already passed the path allowlist, so a plain
   * prefix test is exact. Package-private for the checks.
   */
  static boolean aotCacheSelected(List<String> resourceFlags) {
    for (String flag : resourceFlags) {
      if (flag != null && flag.startsWith("-XX:AOTCache=")) {
        return true;
      }
    }
    return false;
  }

  /**
   * Whether the REAL current VM was launched with the exact CLI grant
   * {@code --enable-native-access=ALL-UNNAMED}, read through {@link
   * #vmInputArguments} (See Note [Cold-Start argv-First VM Input
   * Arguments]). Fail-closed (false) when both sources are unavailable.
   * Package-private for the checks.
   */
  static boolean cliGrantPresent() {
    return vmInputArguments().contains(NATIVE_ACCESS_FLAG);
  }

  /**
   * Preserve resource caps selected as actual VM input arguments, plus
   * defaults for every dimension the user did not cap.
   */
  private static List<String> selectedResourceFlags() {
    List<String> selected = new ArrayList<>();
    for (String arg : vmInputArguments()) {
      if (allowlistedResourceFlag(arg)) {
        selected.add(arg);
      }
    }
    // Wave 19-5 (shared Leyden -XX:AOTCache): an explicit opt-out owns the
    // AOT dimension — a stale -XX:AOTCache=... on the input args never
    // survives into the exec'd image when GHC_JVM_NO_AOT=1 or
    // -Dghcjvm.aot=false is set. Otherwise the AOT flags ride along
    // verbatim (already allowlisted), so record/create/use launches keep
    // their exact cache configuration across the genuine exec.
    if (aotDisabled()) {
      selected.removeIf(
          flag -> flag.startsWith("-XX:AOTCache=")
              || flag.startsWith("-XX:AOTConfiguration=")
              || flag.startsWith("-XX:AOTMode="));
    }
    return withJitDefaults(withDefaultCaps(selected));
  }

  /**
   * Wave 19-5 shared Leyden {@code -XX:AOTCache} opt-out (graceful,
   * zero-warning fallback; preserves {@code INV-COMP-003} across JDKs).
   *
   * <p>True when the AOT dimension is explicitly disabled: {@code
   * GHC_JVM_NO_AOT} in {@code 1/true/yes} (case-insensitive, blank-padded
   * tolerated), or {@code -Dghcjvm.aot=false}. Any other value (including
   * an unset variable) leaves AOT enabled. Package-private for the checks.
   */
  static boolean aotDisabled() {
    String env = System.getenv(AOT_DISABLE_ENV);
    if (env != null) {
      String norm = env.strip().toLowerCase(java.util.Locale.ROOT);
      if (norm.equals("1") || norm.equals("true") || norm.equals("yes")) {
        return true;
      }
    }
    return "false".equals(System.getProperty(AOT_PROPERTY));
  }

  /**
   * Wave 19 integration: whether the current runtime is GraalVM (HotSpot
   * {@code -XX:AOTCache} does not apply there). Matches the Python
   * {@code is_graal_java} probe ({@code -version} output) via the
   * equivalent in-process properties: GraalVM identifies in
   * {@code java.vm.name} ({@code "OpenJDK 64-Bit Server VM (GraalVM ...)"}).
   */
  static boolean isGraalRuntime() {
    return containsGraal(System.getProperty("java.vm.name", ""))
        || containsGraal(System.getProperty("java.vendor", ""))
        || containsGraal(System.getProperty("java.runtime.name", ""));
  }

  private static boolean containsGraal(String s) {
    int n = s.length();
    // ASCII case-insensitive "graal" scan, no locale/regex on the launch path.
    for (int i = 0; i + 5 <= n; i++) {
      char c0 = s.charAt(i);
      if ((c0 == 'g' || c0 == 'G')
          && (s.charAt(i + 1) == 'r' || s.charAt(i + 1) == 'R')
          && (s.charAt(i + 2) == 'a' || s.charAt(i + 2) == 'A')
          && (s.charAt(i + 3) == 'a' || s.charAt(i + 3) == 'A')
          && (s.charAt(i + 4) == 'l' || s.charAt(i + 4) == 'L')) {
        return true;
      }
    }
    return false;
  }

  /**
   * Wave 19-5 shared Leyden cache pointer for launcher-side resolution:
   * the {@code GHC_JVM_AOT_CACHE} path when set to an existing regular
   * {@code .aot} file and AOT is not disabled, else null (graceful
   * zero-warning fallback: absent, blank, malformed, or missing files
   * simply mean "run without a cache"). Package-private for the checks.
   */
  static String resolveAotCachePath() {
    if (aotDisabled()) {
      return null;
    }
    // Wave 19 integration: a GraalVM runtime never maps a HotSpot AOTCache
    // (an unrecognized -XX flag fails JVM startup), so a leaked
    // GHC_JVM_AOT_CACHE falls back silently here exactly as the Python
    // resolution layer already refuses to set it for GraalVM java
    // (leyden_aot_cache.is_graal_java). Plain system properties only, no
    // subprocess: this runs on the launch path of every re-exec.
    if (isGraalRuntime()) {
      return null;
    }
    String raw = System.getenv(AOT_CACHE_ENV);
    if (raw == null || raw.isBlank()) {
      return null;
    }
    if (!allowlistedAotPathFlag("-XX:AOTCache=" + raw, "-XX:AOTCache=", ".aot")) {
      return null;
    }
    if (!Files.isRegularFile(Path.of(raw))) {
      return null;
    }
    return raw;
  }

  /**
   * W3-6 plus Perf Wave 11-6: append the huge-methods C2 opt-out and the
   * compact-headers opt-in to the exec'd child's flags, each on its own
   * independent dimension. A user-supplied {@code DontCompileHugeMethods} of
   * either polarity suppresses only the huge-methods default (the compact
   * default is still added unless the user also picked a {@code
   * UseCompactObjectHeaders} polarity), and an explicit {@code
   * -XX:-UseCompactObjectHeaders} opt-out suppresses only the compact
   * default. Applied here (not in {@link #withDefaultCaps} or {@link
   * #execArgv}, whose shapes are pinned) so only the real exec argv gains
   * the flags.
   */
  static List<String> withJitDefaults(List<String> flags) {
    boolean huge = false;
    boolean compact = false;
    for (String flag : flags) {
      if (flag == null) continue;
      if (flag.contains("DontCompileHugeMethods")) huge = true;
      if (flag.contains("UseCompactObjectHeaders")) compact = true;
    }
    if (huge && compact) return flags;
    List<String> out = new ArrayList<>(flags);
    if (!huge) out.add(HUGE_METHODS_FLAG);
    if (!compact) out.add(COMPACT_HEADERS_FLAG);
    return List.copyOf(out);
  }

  /**
   * {@code selected} plus {@link #DEFAULT_HEAP_FLAG} / {@link
   * #DEFAULT_CPU_FLAG} for dimensions the user did not cap. A heap cap
   * is a valid {@code -Xmx} or a valid {@code MaxRAMPercentage} ({@code
   * -Xms} sizes the floor, not the ceiling, so it never suppresses the
   * default); a CPU cap is a valid {@code ActiveProcessorCount}.
   * Package-private for the checks.
   */
  static List<String> withDefaultCaps(List<String> selected) {
    boolean heap = false;
    boolean cpu = false;
    for (String flag : selected) {
      if (flag == null) continue;
      if (isHeapSizeFlag(flag)) heap = true;
      if (flag.startsWith("-XX:MaxRAMPercentage=") && allowlistedResourceFlag(flag)) heap = true;
      if (isCpuFlag(flag)) cpu = true;
    }
    if (heap && cpu) return List.copyOf(selected);
    List<String> out = new ArrayList<>(selected);
    if (!heap) out.add(DEFAULT_HEAP_FLAG);
    if (!cpu) out.add(DEFAULT_CPU_FLAG);
    return List.copyOf(out);
  }

  /** Preserve only explicitly selected paths, never all VM properties. */
  static String selectedPathProperty(String name) {
    if (!"java.io.tmpdir".equals(name) && !"user.home".equals(name)) return null;
    String prefix = "-D" + name + "=";
    String selected = null;
    for (String arg : vmInputArguments()) {
      if (arg.startsWith(prefix)) {
        String value = arg.substring(prefix.length());
        selected = value.isBlank() ? null : value;
      }
    }
    return selected;
  }

  /**
   * Explicit {@code -Djava.io.tmpdir} wins; else the owned standard
   * {@code TMPDIR}. This JDK ignores {@code $TMPDIR} when computing
   * {@code java.io.tmpdir} (it resolves system temp instead), so without
   * explicit forwarding the exec'd image extracts native assets outside
   * the owned dir — fatal under a deny profile. Blank/relative/NUL
   * values fall back to null (VM default); never throws. An image that
   * skips the exec (explicit user {@code -Xrs}) gets no forwarding:
   * the VM resolves temp itself there (documented launcher behavior).
   * Package-private for the checks.
   */
  static String orOwnedTmpDir(String selected, String ownedTmpDir) {
    if (selected != null && !selected.isBlank()) return selected;
    if (ownedTmpDir == null || ownedTmpDir.isBlank() || !ownedTmpDir.startsWith("/")) return null;
    if (ownedTmpDir.indexOf('\0') >= 0) return null;
    return ownedTmpDir;
  }

  /**
   * Explicit fast-runtime selection to carry into the exec'd image. Reads
   * the live {@code ghcjvm.fastRuntime} system property and returns the
   * validated value, or null when unset, blank, or unsafe (the child then
   * applies {@link JarMain}'s null-implies-true default). Accepts {@code
   * true}/{@code false} and any other safe single-token value (no
   * whitespace or ISO control, so the flag stays one argv element with no
   * shell to split it); anything else is dropped, never forwarded raw.
   * Package-private for the checks.
   */
  static String selectedFastRuntime() {
    String value = System.getProperty(FAST_RUNTIME_PROPERTY);
    if (value == null || value.isBlank()) {
      return null;
    }
    if ("true".equals(value) || "false".equals(value)) {
      return value;
    }
    for (int i = 0; i < value.length(); i++) {
      char c = value.charAt(i);
      if (Character.isWhitespace(c) || Character.isISOControl(c)) {
        return null;
      }
    }
    return value;
  }

  /**
   * Slice-4 profiling selection for the exec argv: the raw value of one
   * launch property when it is a safe single token (no whitespace or ISO
   * control, so the flag stays one argv element with no shell to split
   * it); blank or unsafe values select nothing and are dropped, never
   * forwarded raw. Package-private for the checks.
   */
  static String selectedSingleToken(String property) {
    String value = System.getProperty(property);
    if (value == null || value.isBlank()) {
      return null;
    }
    for (int i = 0; i < value.length(); i++) {
      char c = value.charAt(i);
      if (Character.isWhitespace(c) || Character.isISOControl(c)) {
        return null;
      }
    }
    return value;
  }

  /*
   * Note [Regex-Free Flag Matchers]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The launch path accepts only closed flag shapes (a fixed prefix, ASCII
   * digits, one optional size suffix). The legacy implementation compiled
   * six `java.util.regex` patterns at class init, pulling the whole regex
   * engine into both the throwaway pre-exec image and the fresh post-exec
   * image on every cold launch. The matchers below decide the identical
   * languages with explicit character scans over `java.base` strings only;
   * each accepts exactly what the corresponding legacy pattern matched
   * (full-string match, ASCII only, no locale, no Unicode digits), and the
   * numeric-percentage value still flows through `Double.parseDouble`, so
   * the accepted value set is bit-identical.
   */

  /** {@code -Xmx<N>[sfx]} (never {@code -Xms}: the floor is not a ceiling). */
  private static boolean isHeapSizeFlag(String arg) {
    return isSuffixedBytesFlag(arg, "-Xmx");
  }

  /** {@code -XX:ActiveProcessorCount=[1-9][0-9]*}. */
  private static boolean isCpuFlag(String arg) {
    String prefix = "-XX:ActiveProcessorCount=";
    if (arg == null || !arg.startsWith(prefix)) return false;
    int i = prefix.length();
    int n = arg.length();
    if (i >= n || arg.charAt(i) < '1' || arg.charAt(i) > '9') return false;
    i++;
    while (i < n && arg.charAt(i) >= '0' && arg.charAt(i) <= '9') i++;
    return i == n;
  }

  /**
   * {@code prefix + [0-9]+ + optional [kKmMgGtT]} to end of string.
   * Covers {@code -Xmx}, {@code -Xms}, {@code -XX:MaxDirectMemorySize=},
   * {@code -XX:MaxMetaspaceSize=}, and {@code -XX:ReservedCodeCacheSize=}.
   */
  private static boolean isSuffixedBytesFlag(String arg, String prefix) {
    if (arg == null || !arg.startsWith(prefix)) return false;
    int i = prefix.length();
    int n = arg.length();
    if (i >= n || arg.charAt(i) < '0' || arg.charAt(i) > '9') return false;
    while (i < n && arg.charAt(i) >= '0' && arg.charAt(i) <= '9') i++;
    if (i == n) return true;
    if (i + 1 != n) return false;
    char s = arg.charAt(i);
    return s == 'k' || s == 'K' || s == 'm' || s == 'M' || s == 'g' || s == 'G'
        || s == 't' || s == 'T';
  }

  /** Shape of {@code -XX:MaxRAMPercentage=<digits>[.<digits>]} (value checked separately). */
  private static boolean isRamPercentShape(String arg) {
    String prefix = "-XX:MaxRAMPercentage=";
    if (arg == null || !arg.startsWith(prefix)) return false;
    int i = prefix.length();
    int n = arg.length();
    if (i >= n || arg.charAt(i) < '0' || arg.charAt(i) > '9') return false;
    while (i < n && arg.charAt(i) >= '0' && arg.charAt(i) <= '9') i++;
    if (i == n) return true;
    if (arg.charAt(i) != '.') return false;
    i++;
    if (i >= n || arg.charAt(i) < '0' || arg.charAt(i) > '9') return false;
    while (i < n && arg.charAt(i) >= '0' && arg.charAt(i) <= '9') i++;
    return i == n;
  }

  static boolean allowlistedResourceFlag(String arg) {
    if (arg == null) return false;
    if (isSuffixedBytesFlag(arg, "-Xmx")
        || isSuffixedBytesFlag(arg, "-Xms")
        || isCpuFlag(arg)
        || isSuffixedBytesFlag(arg, "-XX:MaxDirectMemorySize=")
        || isSuffixedBytesFlag(arg, "-XX:MaxMetaspaceSize=")) return true;
    if (isSuffixedBytesFlag(arg, "-XX:ReservedCodeCacheSize=") || "-XX:-UsePerfData".equals(arg)) return true;
    if ("-XX:-DontCompileHugeMethods".equals(arg) || "-XX:+DontCompileHugeMethods".equals(arg)) {
      return true;
    }
    if ("-XX:+UseCompactObjectHeaders".equals(arg)
        || "-XX:-UseCompactObjectHeaders".equals(arg)) {
      return true;
    }
    // Perf Wave 12-1 (JDK 25 JVM/GC/JIT + GraalVM 25 flag matrix): safe,
    // single-token GC/JIT tuning flags, forwarded only when explicitly
    // present on the VM input arguments. Fail-closed: every other spelling
    // (whitespace/NUL, zero/negative/malformed numerics, foreign -D keys,
    // agents, bootclasspath surgery, OOM hooks) falls through to the
    // refusal below.
    if ("-XX:+UseParallelGC".equals(arg)
        || "-XX:-UseParallelGC".equals(arg)
        || "-XX:+UseZGC".equals(arg)
        || "-XX:-UseZGC".equals(arg)
        || "-XX:+UseG1GC".equals(arg)
        || "-XX:-UseG1GC".equals(arg)
        || "-XX:+UseSerialGC".equals(arg)
        || "-XX:-UseSerialGC".equals(arg)) {
      return true;
    }
    if ("-XX:+UseJVMCICompiler".equals(arg) || "-XX:-UseJVMCICompiler".equals(arg)) {
      return true;
    }
    if ("-Djdk.graal.PartialEscapeAnalysis=true".equals(arg)
        || "-Djdk.graal.PartialEscapeAnalysis=false".equals(arg)) {
      return true;
    }
    if (allowlistedRangedFlag(arg, "-XX:NewRatio=", 1, 64)
        || allowlistedRangedFlag(arg, "-XX:SurvivorRatio=", 1, 64)
        || allowlistedRangedFlag(arg, "-XX:FreqInlineSize=", 1, 8192)
        || allowlistedRangedFlag(arg, "-XX:MaxInlineSize=", 1, 4096)
        || allowlistedRangedFlag(arg, "-XX:MaxInlineLevel=", 1, 64)) {
      return true;
    }
    // Perf Wave 15-4 (JDK 25 Project Leyden, JEP 483/514/515): AOT class
    // loading/linking, method-profiling, and code-cache flags on dynamic
    // JVM-GHC JARs. Modes are an exact closed set; cache/configuration
    // values are single-token relative-or-absolute paths with the
    // conventional suffixes, fail-closed on whitespace/NUL/control chars,
    // shell metacharacters, `..` segments, and overlong values.
    if (allowlistedAotModeFlag(arg)
        || allowlistedAotPathFlag(arg, "-XX:AOTCache=", ".aot")
        || allowlistedAotPathFlag(arg, "-XX:AOTConfiguration=", ".aotconf")) {
      return true;
    }
    if (!isRamPercentShape(arg)) return false;
    try {
      double value = Double.parseDouble(arg.substring(arg.indexOf('=') + 1));
      return value > 0.0 && value <= 100.0;
    } catch (NumberFormatException e) {
      return false;
    }
  }

  /**
   * Wave 12-1 ranged numeric flag: {@code prefix} followed by a plain
   * positive decimal integer within [{@code minValue}, {@code maxValue}].
   * Fail-closed: null, embedded whitespace/NUL/control characters, empty,
   * signed, non-digit, or out-of-range values all return false.
   * Package-private for the checks.
   */
  static boolean allowlistedRangedFlag(String arg, String prefix, int minValue, int maxValue) {
    if (arg == null || !arg.startsWith(prefix)) return false;
    for (int i = 0; i < arg.length(); i++) {
      char c = arg.charAt(i);
      if (Character.isWhitespace(c) || Character.isISOControl(c) || c == '\0') return false;
    }
    String digits = arg.substring(prefix.length());
    if (digits.isEmpty() || digits.length() > 10) return false;
    for (int i = 0; i < digits.length(); i++) {
      char c = digits.charAt(i);
      if (c < '0' || c > '9') return false;
    }
    int value;
    try {
      value = Integer.parseInt(digits);
    } catch (NumberFormatException e) {
      return false;
    }
    return value >= minValue && value <= maxValue;
  }

  /**
   * Wave 15-4 Project Leyden {@code -XX:AOTMode} allowlist (JEP 483/514/515,
   * JDK 25): the closed training/assembly/production mode set. Exact match
   * only — any other spelling (empty, signed, suffixed, whitespace/NUL
   * padded, or {@code use}, which Temurin 25.0.3 rejects with
   * "Unrecognized value use for AOTMode. Must be one of the following:
   * off, record, create, auto, on") refuses. {@code off} is included as
   * the explicit, fail-safe disable direction. Package-private for the
   * checks.
   */
  static boolean allowlistedAotModeFlag(String arg) {
    return "-XX:AOTMode=record".equals(arg)
        || "-XX:AOTMode=create".equals(arg)
        || "-XX:AOTMode=on".equals(arg)
        || "-XX:AOTMode=auto".equals(arg)
        || "-XX:AOTMode=off".equals(arg);
  }

  /**
   * Wave 15-4 Project Leyden path allowlist (JEP 483/514/515, JDK 25):
   * {@code prefix} plus a single-token cache/configuration path with the
   * conventional {@code suffix} ({@code .aot} / {@code .aotconf}). The
   * value must be 1..4096 chars, contain no whitespace, NUL, ISO control,
   * shell metacharacter ({@code ;|&$`'"\\(){}[]<>*?!~#^=} or backtick), and
   * no {@code ..} segment, so the flag stays one argv element with no shell
   * to split it and no directory escape. Package-private for the checks.
   */
  static boolean allowlistedAotPathFlag(String arg, String prefix, String suffix) {
    if (arg == null || !arg.startsWith(prefix)) {
      return false;
    }
    if (arg.length() > 4096) {
      return false;
    }
    String path = arg.substring(prefix.length());
    if (path.length() <= suffix.length() || !path.endsWith(suffix)) {
      return false;
    }
    if (path.contains("..")) {
      return false;
    }
    for (int i = 0; i < arg.length(); i++) {
      char c = arg.charAt(i);
      if (Character.isWhitespace(c) || Character.isISOControl(c) || c == '\0') {
        return false;
      }
      switch (c) {
        case ';', '|', '&', '$', '`', '\'', '"', '\\', '(', ')', '{', '}', '[', ']', '<', '>', '*', '?', '!', '~', '#', '^', '=':
          // '=' is rejected everywhere: the only '=' is the prefix
          // separator (prefix itself contains it, so any further '=' is
          // in the value). All others are shell metacharacters.
          if (!(c == '=' && i < prefix.length())) {
            return false;
          }
          break;
        default:
          break;
      }
    }
    return true;
  }

  /**
   * The current JDK's {@code java} binary ({@code java.home/bin/java}).
   * Must exist and be executable, else loud refusal. Package-private for
   * the checks; production callers go through {@link #ensureGrants}.
   */
  static String javaBin() {
    String home = System.getProperty("java.home", "");
    Path javaBin = Path.of(home, "bin", "java");
    if (home.isEmpty() || !Files.isRegularFile(javaBin) || !Files.isExecutable(javaBin)) {
      throw new IllegalStateException(
          "REFUSED: Reexec cannot resolve the current JDK java binary from java.home='"
              + home
              + "' (expected an executable at "
              + javaBin
              + ")");
    }
    return javaBin.toString();
  }

  /**
   * Single genuine {@code execv(argv)} via public FFM. Never returns on
   * success (the image is replaced). On failure throws once with errno and
   * the exact argv — no retry, no spawn fallback. Argv C buffers live in one
   * confined arena whose lifetime covers exactly the call (on success the
   * process is replaced, so no cleanup runs or needs to).
   */
  @SuppressWarnings("restricted")
  private static void exec(List<String> argv) {
    Linker linker = Linker.nativeLinker();
    MemorySegment execvAddr = null;
    RuntimeException lastLookupFailure = null;
    for (String candidate : PosixLibcLookup.candidates()) {
      SymbolLookup lookup;
      try {
        lookup = SymbolLookup.libraryLookup(candidate, Arena.global());
      } catch (IllegalCallerException e) {
        throw new IllegalStateException(
            "REFUSED: Reexec libc link denied for "
                + candidate
                + " (this module has no native access; the launcher jar manifest"
                + " must carry 'Enable-Native-Access: ALL-UNNAMED'): " + e,
            e);
      } catch (RuntimeException e) {
        lastLookupFailure = e;
        continue;
      }
      var found = lookup.find("execv");
      if (found.isEmpty()) {
        continue;
      }
      execvAddr = found.get();
      break;
    }
    if (execvAddr == null) {
      throw new IllegalStateException(
          "REFUSED: Reexec found execv in no frozen libc candidate "
              + PosixLibcLookup.candidates()
              + (lastLookupFailure == null ? "" : ": " + lastLookupFailure)
              + "; argv=" + argv,
          lastLookupFailure);
    }
    MethodHandle execv;
    try {
      execv =
          linker.downcallHandle(
              execvAddr,
              FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.ADDRESS, ValueLayout.ADDRESS),
              Linker.Option.captureCallState("errno"));
    } catch (RuntimeException e) {
      throw new IllegalStateException(
          "REFUSED: Reexec execv linkage failed: " + e + "; argv=" + argv, e);
    }
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment path = cString(arena, argv.get(0));
      MemorySegment vec = arena.allocate(ValueLayout.ADDRESS.byteSize() * (argv.size() + 1));
      for (int i = 0; i < argv.size(); i++) {
        vec.setAtIndex(ValueLayout.ADDRESS, i, cString(arena, argv.get(i)));
      }
      vec.setAtIndex(ValueLayout.ADDRESS, argv.size(), MemorySegment.NULL);
      MemorySegment state = arena.allocate(execCapture());
      int rc;
      try {
        rc = (int) execv.invokeExact(state, path, vec);
      } catch (Throwable t) {
        throw new IllegalStateException(
            "REFUSED: Reexec execv call failed: " + t + "; argv=" + argv, t);
      }
      int errno = state.get(ValueLayout.JAVA_INT, execCaptureErrnoOff);
      throw new IllegalStateException(
          "REFUSED: Reexec execv returned rc=" + rc + " errno=" + errno + "; argv=" + argv);
    }
  }

  /** W304 cold refusal: an argv word containing NUL would truncate at execv. */
  private static void requireNoNul(String what, String value) {
    if (value != null && value.indexOf('\0') >= 0) {
      throw new IllegalStateException(
          "REFUSED: Reexec execArgv " + what + " contains a NUL character: " + value);
    }
  }

  /** Explicit UTF-8 NUL-terminated C string (no charset/terminator ambiguity). */
  private static MemorySegment cString(Arena arena, String s) {
    byte[] bytes = (s + "\0").getBytes(StandardCharsets.UTF_8);
    return arena.allocateFrom(ValueLayout.JAVA_BYTE, bytes);
  }
}
