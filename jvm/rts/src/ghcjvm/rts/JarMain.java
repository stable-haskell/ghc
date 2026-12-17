// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.IOException;
import java.net.URISyntaxException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.util.ArrayList;
import java.nio.file.Path;
import java.util.Arrays;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.concurrent.Callable;

/**
 * Packaged executable entry point (Goal 0028 packaging): the {@code
 * Main-Class} of a {@code java -jar Hello.jar} program. Runs the actual
 * compiled Haskell program through the recorded root identity and the
 * SAME {@link Main#runPackaged} path as unpackaged {@code --io} —
 * explicit stack, Loader/Linker validation, normal shutdown — never a
 * bypass, never numbered-inference, never user entry selection.
 *
 * <p>Strict order: (0) packaged stack-limit/grace validation (checked
 * values explicitly set are carried through the re-exec, unset stays
 * unset); (1) {@link Reexec#ensureGrants} (genuine exec
 * for {@code -Xrs} when the marker is absent; precedes ANY native
 * selection or process-lifetime pipe creation); (2) the single
 * central-directory scan ({@code Main.LazyJar.scan}), then the RTS
 * tiers in pinned order — launch properties, the baked in-JAR
 * {@code META-INF/ghc-jvm-rts-options} marker (See Note [Baked RTS
 * options marker]), {@code GHCRTS}, bracket-parsed argv — all over
 * that one scan; (3) {@link NativeAssets#bindPackagedAssets} reusing
 * that scan (selected packaged assets only, no repository/Nix/tmp-build
 * paths, no second jar probe); (4) read and validate {@code
 * META-INF/ghcjvm/entry.json} (schema 1, io true, exact root identity +
 * declaring module); (5) {@link Main#runPackaged} with profile
 * {@code native} and argv0 = jar path. A
 * SIGNAL outcome is delivered HERE at this true outer boundary (after
 * cleanup + unbind inside runIo), or faults loudly on a refused route.
 *
 * <p>Scan runs before bind so the archive is opened exactly once. A scan
 * refusal and a bind refusal are both loud {@code EXIT_LOAD} (scan wins
 * by order when both would fail). The select-native lanes read only the
 * role-binding properties set by bind (verified: {@code
 * PosixFdOps.selectNativeProfile} reads no allowUserFfi/embedded state),
 * so the scan's side effects (embedded-lib registration) before bind are
 * order-neutral for selection.
 *
 * <p>The user command is only {@code java -jar}. No custom classpath,
 * no manual {@code -D}, no wrapper, no manual VM flags: the manifest
 * carries {@code Enable-Native-Access: ALL-UNNAMED} and {@code -Xrs}
 * arrives via the re-exec above.
 */
public final class JarMain {
  private JarMain() {}

  /** Program-entry resource, recorded by the compiler at build time. */
  static final String ENTRY_RESOURCE = "META-INF/ghcjvm/entry.json";

  /*
   * Note [In-JAR prim-bounds marker]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * A compile carrying `-fcheck-prim-bounds` bakes exactly one marker
   * entry into the program JAR (compiler `Main.CHECK_PRIM_BOUNDS_MARKER`,
   * preserved by executable assembly). The direct `java -jar` lane has
   * no wrapper to map that marker onto `-Dghcjvm.checkPrimBounds=true`,
   * so without this honouring step the RTS bounds trap (exit 134) and
   * the checked-memcpy overlap traps never arm on that lane: bounds
   * rows exit 4 and overlap rows exit 0 (w262-03). `applyPrimBoundsMarker`
   * mirrors the wrapper probe fail-closed: absent marker arms nothing
   * (unchecked lane untouched), exact bytes arm the pre-existing runtime
   * property, present-but-malformed bytes (wrong or oversize) refuse
   * with `EXIT_LOAD`. Duplicate entries already refuse in the single
   * `LazyJar.scan`.
   */
  /** Prim-bounds marker resource, baked only on `-fcheck-prim-bounds` compiles. */
  static final String PRIM_BOUNDS_MARKER = "META-INF/ghc-jvm-check-prim-bounds";

  /**
   * Exact marker bytes (deterministic mirror of the compiler constant),
   * as a literal: class loading a cold fork pays no charset lookup or
   * {@code getBytes} encode for a marker most JARs do not carry (w278-s4d).
   */
  static final byte[] PRIM_BOUNDS_MARKER_BYTES = {
    'c', 'h', 'e', 'c', 'k', '-', 'p', 'r', 'i', 'm', '-', 'b', 'o', 'u', 'n', 'd', 's', '\n'
  };

  /** Runtime property the exact marker arms (the wrapper's `-D` spelling). */
  static final String PRIM_BOUNDS_PROPERTY = "ghcjvm.checkPrimBounds";

  /**
   * Honour the in-JAR prim-bounds marker over the already-scanned view:
   * {@code 0} to continue (marker absent, or exact marker armed), {@link
   * Abi#EXIT_LOAD} on a present-but-malformed marker. See Note [In-JAR
   * prim-bounds marker].
   */
  static int applyPrimBoundsMarker(Main.LazyJar lazy) {
    if (!lazy.contains(PRIM_BOUNDS_MARKER)) {
      return 0;
    }
    byte[] raw;
    try {
      raw = lazy.fetch(PRIM_BOUNDS_MARKER);
    } catch (IOException e) {
      System.err.println(
          "ghc-jvm: REFUSED: prim-bounds marker unreadable: " + e.getMessage());
      return Abi.EXIT_LOAD;
    }
    if (!Arrays.equals(raw, PRIM_BOUNDS_MARKER_BYTES)) {
      System.err.println(
          "ghc-jvm: REFUSED: malformed prim-bounds marker entry: " + PRIM_BOUNDS_MARKER);
      return Abi.EXIT_LOAD;
    }
    System.setProperty(PRIM_BOUNDS_PROPERTY, "true");
    return 0;
  }

  /*
   * Note [Baked RTS options marker]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * A link carrying `-with-rtsopts=<payload>` (the checked production
   * route, `JvmProductionExecutable.packageProductionExecutableSnapshotWithRtsOptions`)
   * bakes exactly one marker entry into the program JAR: three
   * LF-terminated ASCII lines `GHCRTS1`, the driver's last-wins
   * `-rtsopts` policy (`all`/`some`/`none`/`ignore`/`ignoreAll`), and the
   * payload (at most 16384 bytes of HT or ASCII 32..126, spaces kept;
   * empty means an explicit policy with no default options, a non-empty
   * payload is never blank). Mirroring pinned `rts/RtsFlags.c`
   * `setupRtsFlags`, the baked tier parses ALWAYS, before `GHCRTS` and
   * before the command line, independent of the policy it encodes. The
   * policy then locks (`RtsFlags.lockBakedPolicy`): neither a later
   * `-rtsopts` argv/GHCRTS token nor `GHCRTS` itself can unlock or
   * override it, so the baked defaults cannot be bypassed at runtime.
   * A missing marker preserves the legacy launch-property/argv lane
   * unchanged. Unsupported metadata (bad header/policy/shape/bytes)
   * refuses fail-closed with `EXIT_LOAD`; a malformed baked SIZE gets
   * the pinned startup diagnostic and exit 1 (see
   * `RtsFlags.applyBakedPayload`). Duplicate entries already refuse in
   * the single `LazyJar.scan`; the caller owns closing {@code lazy}.
   */
  /** Baked RTS-options resource, present on links with defaults or an explicit policy. */
  static final String RTS_OPTIONS_RESOURCE = "META-INF/ghc-jvm-rts-options";

  /** Pinned payload bound in bytes (payload line only, LF excluded). */
  static final int RTS_OPTIONS_MAX_PAYLOAD_BYTES = 16384;

  /** Print the malformed-marker refusal; callers map it to {@code EXIT_LOAD}. */
  private static int refuseMalformedRtsOptions() {
    System.err.println(
        "ghc-jvm: REFUSED: malformed baked RTS options entry: " + RTS_OPTIONS_RESOURCE);
    return Abi.EXIT_LOAD;
  }

  /** Index of {@code needle} in {@code raw} at or after {@code from}, or -1. */
  private static int indexOfLf(byte[] raw, int from) {
    for (int i = from; i < raw.length; i++) {
      if (raw[i] == '\n') {
        return i;
      }
    }
    return -1;
  }

  /**
   * Honour the in-JAR baked RTS-options marker over the already-scanned
   * view (See Note [Baked RTS options marker]): {@code 0} to continue
   * (marker absent — legacy behaviour untouched — or marker valid and
   * applied, policy locked), {@code 1} for a pinned malformed-size
   * diagnostic (already printed), {@link Abi#EXIT_LOAD} for unsupported
   * metadata or a non-size baked-flag refusal. Runs after
   * {@link RtsFlags#applyLaunchProperties()} and before
   * {@link RtsFlags#applyEnv()} / argv parsing. The caller closes
   * {@code lazy} on every path.
   */
  static int applyBakedRtsOptions(Main.LazyJar lazy, String appJarPath) {
    if (!lazy.contains(RTS_OPTIONS_RESOURCE)) {
      return 0;
    }
    byte[] raw;
    try {
      raw = lazy.fetch(RTS_OPTIONS_RESOURCE);
    } catch (IOException e) {
      System.err.println(
          "ghc-jvm: REFUSED: baked RTS options unreadable: " + e.getMessage());
      return Abi.EXIT_LOAD;
    }
    // GHCRTS1, ignoreAll (longest mode), and the three LF bytes.
    if (raw.length > RTS_OPTIONS_MAX_PAYLOAD_BYTES + 19) {
      return refuseMalformedRtsOptions();
    }
    int lf1 = indexOfLf(raw, 0);
    int lf2 = lf1 < 0 ? -1 : indexOfLf(raw, lf1 + 1);
    int lf3 = lf2 < 0 ? -1 : indexOfLf(raw, lf2 + 1);
    // Exactly three LF-terminated lines and nothing after the third LF.
    if (lf3 < 0 || lf3 != raw.length - 1) {
      return refuseMalformedRtsOptions();
    }
    if (!"GHCRTS1".equals(new String(raw, 0, lf1, StandardCharsets.US_ASCII))) {
      return refuseMalformedRtsOptions();
    }
    String policy = new String(raw, lf1 + 1, lf2 - lf1 - 1, StandardCharsets.US_ASCII);
    RtsFlags.RtsoptsMode mode =
        switch (policy) {
          case "all" -> RtsFlags.RtsoptsMode.ALL;
          case "some" -> RtsFlags.RtsoptsMode.SOME;
          case "none" -> RtsFlags.RtsoptsMode.NONE;
          case "ignore" -> RtsFlags.RtsoptsMode.IGNORE;
          case "ignoreAll" -> RtsFlags.RtsoptsMode.IGNORE_ALL;
          default -> null;
        };
    if (mode == null) {
      return refuseMalformedRtsOptions();
    }
    int payloadStart = lf2 + 1;
    int payloadLen = lf3 - payloadStart;
    if (payloadLen > RTS_OPTIONS_MAX_PAYLOAD_BYTES) {
      return refuseMalformedRtsOptions();
    }
    boolean blank = true;
    for (int i = payloadStart; i < lf3; i++) {
      int b = raw[i] & 0xFF;
      if (b != '\t' && (b < 32 || b > 126)) {
        return refuseMalformedRtsOptions();
      }
      if (b != ' ' && b != '\t') {
        blank = false;
      }
    }
    if (payloadLen > 0 && blank) {
      return refuseMalformedRtsOptions();
    }
    String payload =
        new String(raw, payloadStart, payloadLen, StandardCharsets.US_ASCII);
    List<String> tokens = new ArrayList<>();
    int i = 0;
    while (i < payloadLen) {
      while (i < payloadLen && (payload.charAt(i) == ' ' || payload.charAt(i) == '\t')) {
        i++;
      }
      if (i >= payloadLen) {
        break;
      }
      int start = i;
      while (i < payloadLen && payload.charAt(i) != ' ' && payload.charAt(i) != '\t') {
        i++;
      }
      tokens.add(payload.substring(start, i));
    }
    RtsFlags.lockBakedPolicy(mode);
    try {
      RtsFlags.applyBakedPayload(tokens);
    } catch (IllegalStateException e) {
      return startupFlagFailure(appJarPath, e);
    }
    return 0;
  }

  private static int startupFlagFailure(String appJarPath, IllegalStateException failure) {
    if (failure instanceof RtsFlags.Disabled disabled) {
      System.err.println(Main.jarBase(appJarPath) + ": " + disabled.diagnostic);
      return 1;
    }
    if (failure instanceof RtsFlags.BadInterval interval
        && RtsFlags.bakedPolicyLocked()) {
      System.err.println(Main.jarBase(appJarPath) + ": " + interval.diagnostic);
      System.err.flush();
      return 1;
    }
    if (failure instanceof RtsFlags.BadSize size
        && size.diagnostic != null && RtsFlags.bakedPolicyLocked()) {
      System.err.println(Main.jarBase(appJarPath) + ": " + size.diagnostic);
      System.err.flush();
      return 1;
    }
    System.err.println("ghc-jvm: " + failure.getMessage());
    return Abi.EXIT_LOAD;
  }

  /**
   * System property naming the program JAR explicitly (Wave 19-5 shared
   * Leyden {@code -XX:AOTCache} launches): {@code -cp
   * <shared-rts-boot.jar>:<program.jar>
   * -Dghcjvm.app.jar=<program.jar> ghcjvm.rts.JarMain}. When
   * {@code JarMain} is loaded from the shared cache JAR, its own code
   * source points at the shared JAR, not the program — so the program JAR
   * (entry metadata, user modules, native assets) must come from this
   * property (or {@link #APP_JAR_ENV}) instead of the code source.
   */
  static final String APP_JAR_PROPERTY = "ghcjvm.app.jar";

  /** Environment fallback for {@link #APP_JAR_PROPERTY}. */
  static final String APP_JAR_ENV = "GHC_JVM_APP_JAR";

  // ---------------- Note [Zero-Javaagent Inner Timing for AOTCache Compatibility] ----------------
  // A `-javaagent:` launcher flag implicitly loads `java.instrument`, which
  // changes the HotSpot module/classpath fingerprint and invalidates
  // `-XX:AOTCache` archives (cold classloading on short NoFib forks instead
  // of cache hits). The in-sandbox inner timer therefore lives inside
  // `JarMain.main` itself, gated by `INNER_TIMER`:
  // `-Dghcjvm.innerTimer=true` (or the `GHC_JVM_INNER_TIMER_STDERR=1`
  // environment fallback the nofib harness exports) brackets the run with
  // `System.nanoTime()` and prints exactly one `NOFIB_INNER_NS=<elapsed>`
  // line to stderr at exit. Program stdout stays byte-identical, and when
  // the gate is off the timer costs a single static boolean check (zero
  // overhead: no `nanoTime` call, no stderr write).
  /**
   * Inner-timing gate (See Note [Zero-Javaagent Inner Timing for AOTCache Compatibility]).
   * `-Dghcjvm.innerTimer=true` wins, `GHC_JVM_INNER_TIMER_STDERR=1` is the
   * harness fallback; both off means zero overhead. Held in a holder
   * class (w278-s4d) so the property/env scan runs only when {@code main}
   * actually consults the gate, never at {@code JarMain} class load for
   * in-process callers of the entry/stack helpers.
   */
  private static final class InnerTimer {
    static final boolean ON =
        Boolean.getBoolean("ghcjvm.innerTimer")
            || "1".equals(System.getenv("GHC_JVM_INNER_TIMER_STDERR"));

    private InnerTimer() {}
  }

  /**
   * Resolve the program JAR: explicit {@code -Dghcjvm.app.jar} wins, then
   * {@code GHC_JVM_APP_JAR}, else the code-source JAR (classic
   * {@code java -jar} layout where {@code JarMain} lives in the program).
   * An explicitly named but missing JAR is a loud load refusal, never a
   * silent fallback to the wrong archive.
   */
  static Path resolveAppJar(Path selfJar) {
    String prop = System.getProperty(APP_JAR_PROPERTY);
    if (prop != null && !prop.isBlank()) {
      return requireAppJar("-D" + APP_JAR_PROPERTY, prop);
    }
    String env = System.getenv(APP_JAR_ENV);
    if (env != null && !env.isBlank()) {
      return requireAppJar(APP_JAR_ENV, env);
    }
    return selfJar;
  }

  /**
   * System property naming the packaged explicit-stack limit in slots
   * per lane (the ``+RTS -K<size>`` lane: the testsuite target wrapper
   * maps ``-K<size>`` bytes {@code // 8} to this property). Unset or
   * blank keeps {@link Abi#DEFAULT_STACK_LIMIT} unchanged.
   */
  static final String STACK_LIMIT_PROPERTY = "ghcjvm.rts.stackLimit";

  /**
   * Resolve the packaged stack limit: unset/blank means {@link
   * Abi#DEFAULT_STACK_LIMIT}; otherwise the property must be a
   * validated positive slot count (at least 1, fitting a JVM int).
   * Malformed or non-positive values throw fail-closed (the caller
   * maps them to {@link Abi#EXIT_LOAD}), never a silent default.
   */
  static int resolveStackLimit() {
    String raw = System.getProperty(STACK_LIMIT_PROPERTY);
    if (raw == null) {
      return Abi.DEFAULT_STACK_LIMIT;
    }
    // Trim in place (w278-s4d): the common unset/blank and bare-number
    // lanes allocate no substring; only surrounding-space input does.
    int lo = 0;
    int hi = raw.length();
    while (lo < hi && raw.charAt(lo) <= ' ') {
      lo++;
    }
    while (hi > lo && raw.charAt(hi - 1) <= ' ') {
      hi--;
    }
    if (lo == hi) {
      return Abi.DEFAULT_STACK_LIMIT;
    }
    String trimmed = (lo == 0 && hi == raw.length()) ? raw : raw.substring(lo, hi);
    int slots;
    try {
      slots = Integer.parseInt(trimmed);
    } catch (NumberFormatException e) {
      throw new IllegalStateException(
          "REFUSED: -D" + STACK_LIMIT_PROPERTY + " is not a slot count: " + trimmed);
    }
    if (slots <= 0) {
      throw new IllegalStateException(
          "REFUSED: -D" + STACK_LIMIT_PROPERTY + " must be positive: " + trimmed);
    }
    return slots;
  }

  /**
   * System property naming the packaged allocation-limit grace in
   * bytes (the ``+RTS -xq<size>`` lane: the testsuite target wrapper
   * maps ``-xq<size>`` to this property, block-rounded exactly like
   * pinned {@code decodeSize(..., BLOCK_SIZE, HS_INT_MAX) / BLOCK_SIZE}).
   * Unset keeps the pinned native default; a set value must be
   * digits alone (blank or malformed values refuse in
   * {@link #resolveAllocLimitGrace}).
   */
  static final String ALLOC_LIMIT_GRACE_PROPERTY = "ghcjvm.rts.allocLimitGrace";

  /** Pinned {@code BLOCK_SIZE} (``1 << BLOCK_SHIFT``, BLOCK_SHIFT 12). */
  static final long ALLOC_LIMIT_GRACE_BLOCK_BYTES = 4096L;

  /**
   * Resolve and validate the packaged allocation-limit grace: unset
   * means the pinned native default {@code (100*1024) / BLOCK_SIZE}
   * blocks, i.e. {@code 100*1024} bytes; otherwise the property must
   * be digits alone naming a byte count in {@code [BLOCK_SIZE,
   * HS_INT_MAX]} (HS_INT_MAX is {@code Long.MAX_VALUE} on this 64-bit
   * model, so a larger spelling fails the parse below). The
   * effective grace is the count rounded DOWN to a whole block,
   * mirroring pinned {@code allocLimitGrace * BLOCK_SIZE} in
   * {@code rts/Schedule.c}. Blank, signed, or otherwise malformed
   * values and out-of-range counts throw fail-closed (the caller
   * maps them to {@link Abi#EXIT_LOAD}), never a silent default.
   * The packaged preflight calls this beside {@link #resolveStackLimit}
   * and passes the result into {@code Main.runPackaged} like the
   * stack limit, so the value reaches the owning scheduler at
   * construction and no launch property is re-read on a trip.
   * Wrapper-only lane: a direct {@code java -jar ... +RTS -xq<size>}
   * still refuses in {@code RtsFlags.parse} (no {@code -x} case).
   */
  static long resolveAllocLimitGrace() {
    String raw = System.getProperty(ALLOC_LIMIT_GRACE_PROPERTY);
    if (raw == null) {
      return 100L * 1024L;
    }
    int lo = 0;
    int hi = raw.length();
    while (lo < hi && raw.charAt(lo) <= ' ') {
      lo++;
    }
    while (hi > lo && raw.charAt(hi - 1) <= ' ') {
      hi--;
    }
    if (lo == hi) {
      throw new IllegalStateException(
          "REFUSED: -D" + ALLOC_LIMIT_GRACE_PROPERTY + " is blank");
    }
    String trimmed = (lo == 0 && hi == raw.length()) ? raw : raw.substring(lo, hi);
    // Digits alone: signs and any other characters refuse. The parse
    // below still refuses overlong digit strings deterministically
    // (overflow past Long.MAX_VALUE) on this lane.
    for (int i = 0; i < trimmed.length(); i++) {
      char c = trimmed.charAt(i);
      if (c < '0' || c > '9') {
        throw new IllegalStateException(
            "REFUSED: -D" + ALLOC_LIMIT_GRACE_PROPERTY + " is not a byte count: " + trimmed);
      }
    }
    long grace;
    try {
      grace = Long.parseLong(trimmed);
    } catch (NumberFormatException e) {
      throw new IllegalStateException(
          "REFUSED: -D" + ALLOC_LIMIT_GRACE_PROPERTY + " is not a byte count: " + trimmed);
    }
    if (grace < ALLOC_LIMIT_GRACE_BLOCK_BYTES) {
      throw new IllegalStateException(
          "REFUSED: -D" + ALLOC_LIMIT_GRACE_PROPERTY
              + " must be at least one block (4096 bytes): " + trimmed);
    }
    return (grace / ALLOC_LIMIT_GRACE_BLOCK_BYTES) * ALLOC_LIMIT_GRACE_BLOCK_BYTES;
  }

  /** Cold invalid-path refusal (message byte-identical to the inline throw). */
  private static IllegalStateException refuseBadPath(String what, RuntimeException e) {
    return new IllegalStateException(
        "REFUSED: " + what + " is not a valid path: " + e.getMessage());
  }

  /** Cold missing-file refusal (message byte-identical to the inline throw). */
  private static IllegalStateException refuseMissingFile(String what, String raw) {
    return new IllegalStateException(
        "REFUSED: " + what + " is not an existing regular file: " + raw);
  }

  /** Resolve one explicit program-JAR pointer (fail-closed, never null). */
  static Path requireAppJar(String what, String raw) {
    Path named;
    try {
      named = Path.of(raw);
    } catch (RuntimeException e) {
      throw refuseBadPath(what, e);
    }
    if (!Files.isRegularFile(named)) {
      throw refuseMissingFile(what, raw);
    }
    return named;
  }

  /*
   * Note [Cold-Start Trace-Gated Timings]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * `StartupTimings` is opt-in diagnostics (`ghcjvm.startup.trace`),
   * but its class initialization builds the phase enum label map, an
   * `EnumMap`, and a deque on first touch -- paid on EVERY cold fork
   * by the unconditional `startImage`/`begin`/`finish` calls that used
   * to bracket this launcher, for a trace that is unset in production.
   * Both launchers now read the property once (`startupTraceOn`,
   * blank-safe, no allocation on the unset lane) and touch
   * `StartupTimings` only on the traced lane, so the default fork
   * never runs its `<clinit>` at all. Traced launches keep the exact
   * record shape (the gate reads the same property `configured()`
   * reads, before any phase opens). The packaged run also drops its
   * invokedynamic lambda for a named `RunAction`, so the cold path
   * spins no `LambdaMetafactory` hidden class either.
   */
  /** True when the startup-trace property is set non-blank (See Note [Cold-Start Trace-Gated Timings]). */
  static boolean startupTraceOn() {
    String v = System.getProperty("ghcjvm.startup.trace");
    if (v == null) {
      return false;
    }
    for (int i = 0; i < v.length(); i++) {
      if (v.charAt(i) > ' ') {
        return true;
      }
    }
    return false;
  }

  /** Open a timing scope on the traced lane only; null (no class init) otherwise. */
  static StartupTimings.Scope traceScope(boolean on, String phase) {
    return on ? StartupTimings.begin(phase) : null;
  }

  /** Close a maybe-null trace scope (untraced lane). */
  private static void closeScope(StartupTimings.Scope scope) {
    if (scope != null) {
      scope.close();
    }
  }

  /**
   * Named packaged-run action: no lambda-metafactory spin on the cold
   * path. Carries the trace verdict {@code main} already scanned
   * (w291-e12), so the packaged launch pays the
   * {@code ghcjvm.startup.trace} property read exactly once instead of
   * once in {@code main} and again inside {@code run}.
   */
  private static final class RunAction implements Callable<Integer> {
    private final String[] argv;
    private final boolean traceOn;

    RunAction(String[] argv, boolean traceOn) {
      this.argv = argv;
      this.traceOn = traceOn;
    }

    @Override
    public Integer call() {
      return run(argv, traceOn);
    }
  }

  public static void main(String[] argv) {
    // See Note [Zero-Javaagent Inner Timing for AOTCache Compatibility].
    long innerTimerStartNs = InnerTimer.ON ? System.nanoTime() : -1L;
    // See Note [Cold-Start Trace-Gated Timings]: untraced forks never
    // initialize StartupTimings at all.
    boolean traceOn = startupTraceOn();
    int status;
    try {
      if (traceOn) {
        StartupTimings.startImage();
      }
      // Top-level host-fault guard (see Main.guardTopLevel): a host
      // fault escaping run() (heap exhaustion, linkage/initialization
      // or JIT errors, the SIGNAL-routing tripwire) still drains the
      // coalesced stdout and exits with the typed fault status instead
      // of losing output to the JVM default handler.
      status = Main.guardTopLevel(new RunAction(argv, traceOn));
      // True process-exit boundary (packaged twin of Main.main): run() has
      // returned, so any signal delivery attempt already ran inside it; a
      // real signal died first and never reaches here, while a surviving
      // fallback (the helper's 255) still flushes. C flush first, then the
      // coalesced stdout drain (already done in runIo; a no-op when empty),
      // then the Java streams, mirroring Main.main; the C result is discarded
      // and the requested status is preserved.
      Main.flushLibcStdioForProcessExit();
      DeviceWrite.flushStdout();
      System.out.flush();
      System.err.flush();
      if (traceOn) {
        StartupTimings.finish(status);
      }
    } finally {
      // See Note [Zero-Javaagent Inner Timing for AOTCache Compatibility].
      // System.exit does not unwind this frame. Finish timing before
      // requesting exit, including when the guarded action throws.
      if (InnerTimer.ON) {
        System.err.println("NOFIB_INNER_NS=" + (System.nanoTime() - innerTimerStartNs));
        System.err.flush();
      }
    }
    System.exit(status);
  }

  static int run(String[] argv) {
    return run(argv, startupTraceOn());
  }

  private static int run(String[] argv, boolean traceOn) {
    // See Note [Cold-Start Trace-Gated Timings]: one property read gates
    // every phase scope below; the untraced lane opens no scope at all.
    // w291-e12: `main` passes the verdict it already scanned; this
    // overload never re-reads the property.
    Path selfJar;
    try {
      selfJar = Path.of(JarMain.class.getProtectionDomain()
          .getCodeSource().getLocation().toURI());
    } catch (URISyntaxException | SecurityException e) {
      System.err.println("ghc-jvm: cannot locate launcher jar: " + e);
      return Abi.EXIT_LOAD;
    }
    if (!Files.isRegularFile(selfJar)) {
      System.err.println("ghc-jvm: launcher is not a packaged jar: " + selfJar);
      return Abi.EXIT_LOAD;
    }
    // W281-s4d: no argv clone — ensureGrants/parse only read the list
    // (execArgv copies into its own ArrayList); the view shares the
    // launcher-owned argv array for the launcher's lifetime.
    List<String> args = Arrays.asList(argv);
    // (0) Packaged stack limit (+RTS -K lane) and allocation-limit grace
    // (+RTS -xq lane) validate BEFORE the re-exec: the replacement JVM
    // command does not inherit arbitrary -D properties, so a checked
    // value explicitly set here is carried through Reexec (null when
    // unset, or blank for the stack limit whose blank lane keeps the
    // default, leaving the unset argv shape unchanged). A malformed
    // set value refuses EXIT_LOAD in this pre-exec image instead of
    // being silently dropped by the exec or surfacing only on the
    // first allocation-limit trip.
    int stackLimit;
    try {
      stackLimit = resolveStackLimit();
    } catch (IllegalStateException e) {
      System.err.println("ghc-jvm: " + e.getMessage());
      return Abi.EXIT_LOAD;
    }
    long allocLimitGrace;
    try {
      allocLimitGrace = resolveAllocLimitGrace();
    } catch (IllegalStateException e) {
      System.err.println("ghc-jvm: " + e.getMessage());
      return Abi.EXIT_LOAD;
    }
    Integer carryStackLimit = null;
    String rawStackLimit = System.getProperty(STACK_LIMIT_PROPERTY);
    if (rawStackLimit != null) {
      for (int i = 0; i < rawStackLimit.length(); i++) {
        if (rawStackLimit.charAt(i) > ' ') {
          carryStackLimit = stackLimit;
          break;
        }
      }
    }
    Long carryAllocLimitGrace =
        System.getProperty(ALLOC_LIMIT_GRACE_PROPERTY) != null ? allocLimitGrace : null;
    // (1) -Xrs grant next, before any native selection or pipe creation.
    try {
      int grant = Reexec.ensureGrants(selfJar, args, carryAllocLimitGrace, carryStackLimit);
      if (grant != Reexec.CONTINUE_IN_PROCESS) {
        System.err.println("ghc-jvm: re-exec protocol violation: " + grant);
        return Abi.EXIT_LOAD;
      }
    } catch (IllegalStateException | NullPointerException e) {
      System.err.println("ghc-jvm: " + e.getMessage());
      return Abi.EXIT_LOAD;
    }
    // Packaged fast-runtime unlock (Perf Wave 9-6 Part A): enable the
    // pure-performance RTS paths (discarding trace, 20M step cap,
    // stop-on-root-done, fast inbox/AsyncHarness) for every real
    // `java -jar` execution WITHOUT granting user C FFI permission.
    // Set BEFORE Main/Scheduler/Capability/AsyncHarness/Dispatcher/Apply/
    // Pap/Thunk initialize (their FAST flags read at construction). Never
    // touches `ghcjvm.allowUserFfi`: jars without embedded native libs keep
    // the fail-closed Loader/FFI rules. Standalone `java -jar` process:
    // `run` holds for the whole program until `main` calls `System.exit`.
    if (System.getProperty("ghcjvm.fastRuntime") == null) {
      System.setProperty("ghcjvm.fastRuntime", "true");
    }
    // (1b) Program JAR: explicit -Dghcjvm.app.jar / GHC_JVM_APP_JAR for
    // shared-cache -cp launches (JarMain loaded from the shared JAR),
    // else the code-source JAR (classic java -jar layout).
    Path appJar;
    try {
      appJar = resolveAppJar(selfJar);
    } catch (IllegalStateException e) {
      System.err.println("ghc-jvm: " + e.getMessage());
      return Abi.EXIT_LOAD;
    }
    // (1c) stackLimit/allocLimitGrace were resolved in step (0) above,
    // before the re-exec, and flow into runPackaged below.
    // (2) Single central-directory scan FIRST (before bind and before
    // any RTS tier): ONE Wave 35C lazy jar view, so the archive opens
    // exactly once. entry.json inflates through the same fetch path the
    // linker uses, and runPackaged links from the same open view (no
    // second scan, no eager 66 MB inflation). The view closes after the
    // program returns; planning caches every byte it needs before the
    // Haskell run starts. A scan refusal here and a bind refusal below
    // are both loud EXIT_LOAD (scan wins by order when both would fail).
    // W281-s4d: absolutize once (scan + runPackaged share the string);
    // an already-absolute code-source path needs no absolutize copy.
    String appJarPath = appJar.isAbsolute() ? appJar.toString() : appJar.toAbsolutePath().toString();
    Main.LazyJar lazy;
    StartupTimings.Scope jarScanPhase = traceScope(traceOn, "jar_read");
    try {
      lazy = Main.LazyJar.scan(appJarPath);
    } catch (IOException e) {
      System.err.println("ghc-jvm: load failed: " + e.getMessage());
      return Abi.EXIT_LOAD;
    } finally {
      closeScope(jarScanPhase);
    }
    // (1d) RTS flags in pinned source order (w274-s3d, w94): launch
    // properties (-Dghcjvm.rts.*) first, then the baked in-JAR marker
    // (See Note [Baked RTS options marker]: payload always applies,
    // policy locks against GHCRTS/argv bypass; absent marker leaves
    // this lane legacy-identical), then GHCRTS, then bracket-parse argv
    // so only program args reach runPackaged. Previously env ran before
    // properties (T12870g printed baked 3, not env 7) and raw +RTS
    // tokens were captured as program args (T12870a/d, T2047,
    // T14497-compact, rtsflags002 -B). Every refusal here closes the
    // scanned view before returning.
    List<String> progArgs;
    try {
      RtsFlags.applyLaunchProperties();
      int bakedStatus = applyBakedRtsOptions(lazy, appJarPath);
      if (bakedStatus != 0) {
        lazy.close();
        return bakedStatus;
      }
      RtsFlags.applyEnvForProgram(Main.jarBase(appJarPath));
      progArgs = RtsFlags.parse(args);
    } catch (IllegalStateException e) {
      lazy.close();
      return startupFlagFailure(appJarPath, e);
    }
    // (2b) In-JAR prim-bounds marker (See Note [In-JAR prim-bounds
    // marker]): an exact marker arms `ghcjvm.checkPrimBounds` before any
    // native bind or program work, so the direct `java -jar` lane traps
    // bounds/overlap faults exactly like the wrapper lane; a malformed
    // marker refuses fail-closed. Marker-free JARs arm nothing.
    if (applyPrimBoundsMarker(lazy) != 0) {
      lazy.close();
      return Abi.EXIT_LOAD;
    }
    int status;
    try {
      // (3) Packaged native assets for this platform, reusing the scan
      // above (bind-jar choice via lazy.contains, no second JarFile
      // probe). The owned dir is captured: after the lanes bind
      // successfully the extracted FILES are unlinked (the loaded library
      // stays usable through the global arena binding and the
      // process-lifetime pipe), so even signal death leaves zero residue
      // with no hook dependence. Failure paths after a successful bind
      // release too.
      Path ownedDir;
      StartupTimings.Scope nativePhase = traceScope(traceOn, "rts_init");
      try {
        // W33D bind/select split: extraction (jar bytes to fresh dir, cache
        // hit or fresh write) attributes to native_bind; dlopen selection
        // attributes to native_select; both nest inside rts_init, so
        // exclusive times separate the two dlopen-relevant costs.
        StartupTimings.Scope bindPhase = traceScope(traceOn, "native_bind");
        try {
          try {
            ownedDir = bindProgramAssets(selfJar, appJar, lazy);
          } catch (IllegalStateException | NullPointerException e) {
            System.err.println("ghc-jvm: " + e.getMessage());
            return Abi.EXIT_LOAD;
          }
        } finally {
          closeScope(bindPhase);
        }
        StartupTimings.Scope selectPhase = traceScope(traceOn, "native_select");
        try {
          try {
            // SLICE F: Hello-critical lanes bind here; termios/iconv/libm
            // plus the signal pair follow after entry metadata, before the
            // run (see below) — SignalTerminal requires the proven
            // PosixTermOps provider from the auxiliary lanes, so the
            // signal pair must never bind before them. No unlink here:
            // the deferred signal lane dlopens the extracted signal asset
            // below, so the owned dir unlinks only after every lane binds.
            NativeBootstrap.selectNativeCritical();
          } catch (IllegalStateException e) {
            NativeAssets.releasePackagedAssets(ownedDir);
            System.err.println("ghc-jvm: native profile selection failed: " + e.getMessage());
            return Abi.EXIT_LOAD;
          }
        } finally {
          closeScope(selectPhase);
        }
      } finally {
        closeScope(nativePhase);
      }
      // (4) Recorded program entry + (5) the program, through the same
      // open view: entry.json inflates through the same fetch path the
      // linker uses, and runPackaged links from it.
      Map<String, Object> rootId;
      String declaringModule;
      StartupTimings.Scope entryMetadataPhase = traceScope(traceOn, "metadata_parse");
      try {
        byte[] raw;
        try {
          raw = lazy.fetch(ENTRY_RESOURCE);
        } catch (IOException e) {
          NativeAssets.releasePackagedAssets(ownedDir);
          MallocOps.flushCStdioIfNeeded();
          System.err.println("ghc-jvm: link refused: jar has no " + ENTRY_RESOURCE
              + " (jar: " + appJar + ")");
          return Abi.EXIT_LINK;
        }
        // Reader tolerance: the frozen fixture form is canonical bytes plus
        // a trailing LF; strip trailing ASCII whitespace before the strict
        // parse so whitespace never masks the intended semantic refusal.
        // Content validation below stays exact (keys/identity/shape).
        int end = raw.length;
        while (end > 0
            && (raw[end - 1] == ' ' || raw[end - 1] == '\t'
                || raw[end - 1] == '\n' || raw[end - 1] == '\r')) {
          end--;
        }
        Map<String, Object> record =
            Json.obj(Json.parsePrefix(raw, end), "entry.json");
        String entryRefusal = checkEntryRecord(record);
        if (entryRefusal != null) {
          NativeAssets.releasePackagedAssets(ownedDir);
          MallocOps.flushCStdioIfNeeded();
          System.err.println("ghc-jvm: link refused: entry.json: " + entryRefusal
              + " (jar: " + appJar + ")");
          return Abi.EXIT_LINK;
        }
        declaringModule = (String) record.get("declaring_module");
        rootId = Json.obj(record.get("entry"), "entry");
      } catch (Json.Refused e) {
        NativeAssets.releasePackagedAssets(ownedDir);
        MallocOps.flushCStdioIfNeeded();
        System.err.println("ghc-jvm: link refused: entry.json: " + e.getMessage()
            + " (jar: " + appJar + ")");
        return Abi.EXIT_LINK;
      } finally {
        closeScope(entryMetadataPhase);
      }
      // (5) The program, through the recorded root. argv0 = program jar path
      // (the app JAR, not the shared cache JAR, so runPackaged links user
      // modules from the program archive in -cp shared:program launches).
      // SLICE F deferred lanes (termios/iconv/libm) plus the signal pair
      // bind here, after entry metadata and before the run; the
      // scan/bind/metadata window above never pays for them. (Critical
      // lanes already bound above; runPackaged re-selects idempotently
      // and keeps the fail-closed gate for direct callers.) The unlink
      // lands here, after EVERY lane dlopened: the signal lane loads the
      // extracted asset, so an earlier unlink would break its load.
      try {
        NativeBootstrap.selectNativeAuxiliary();
        NativeBootstrap.selectSignalNative();
      } catch (IllegalStateException e) {
        NativeAssets.releasePackagedAssets(ownedDir);
        System.err.println("ghc-jvm: native profile selection failed: " + e.getMessage());
        return Abi.EXIT_LOAD;
      }
      NativeAssets.releasePackagedAssets(ownedDir);
      status = Main.runPackaged(
          lazy, appJarPath, rootId, declaringModule, "native",
          progArgs.toArray(new String[0]), stackLimit, allocLimitGrace);
    } finally {
      lazy.close();
    }
    if (status == Main.SIGNAL_TERMINAL_PENDING) {
      // SOLE packaged delivery site (with Main.main): cleanup done and
      // carrier unbound inside runIo; die by the signal now.
      System.out.flush();
      System.err.flush();
      if (traceOn) {
        StartupTimings.finishSignalPending();
      }
      status = Main.deliverSignalTerminal();
    }
    return Main.hsExit(status);
  }

  /**
   * Choose the bind JAR from the single scan: the program JAR wins when it
   * is the launcher JAR or carries the native index (full self-contained
   * program JAR); a user-only program JAR without one falls back to the
   * shared cache JAR (which carries {@code NATIVE/} in shared-cache
   * {@code -cp} launches).
   */
  static Path selectBindJar(Path selfJar, Path appJar, boolean appHasIndex) {
    if (appJar.equals(selfJar) || appHasIndex) {
      return appJar;
    }
    return selfJar;
  }

  /**
   * Bind packaged native assets for a launch, reusing the single {@code
   * scan}-then-{@code bind} view: the index check reads {@code
   * lazy.contains} (no second {@code JarFile} probe), and when the assets
   * live in the scanned archive itself the bind inflates through that same
   * open view (no second {@code JarFile} open/parse at all). Any bind
   * refusal (missing asset, hash mismatch, unreadable jar) still fails
   * loudly — only the absent-index case falls back, never a corrupt asset.
   * Both shapes skip the JVM-shutdown hook: this launcher unlinks eagerly
   * on every post-bind path (success and selection failure alike), so no
   * hook could ever observe a not-yet-unlinked dir.
   */
  static Path bindProgramAssets(Path selfJar, Path appJar, Main.LazyJar lazy) {
    // W282-s5a: classic java -jar lane (appJar is the launcher JAR) binds
    // from the scanned archive unconditionally, so the INDEX_ENTRY scan
    // probe is skipped entirely; selectBindJar would return appJar
    // regardless of the probe result on this lane.
    if (appJar.equals(selfJar)) {
      return NativeAssets.bindPackagedAssets(appJar, lazy, false);
    }
    Path bindJar = selectBindJar(selfJar, appJar, lazy.contains(NativeAssets.INDEX_ENTRY));
    // W281-s4d: selectBindJar returns the appJar reference itself on both
    // single-open lanes, so identity hits skip both toAbsolutePath calls;
    // the normalized-equality fallback keeps exotic lexical-equal paths exact.
    if (bindJar == appJar
        || bindJar.toAbsolutePath().normalize().equals(appJar.toAbsolutePath().normalize())) {
      // SLICE F single-open: assets live in the scanned program archive.
      return NativeAssets.bindPackagedAssets(bindJar, lazy, false);
    }
    // Shared-cache -cp launch: assets live in the shared jar, a different
    // archive from the scanned program jar, so bind from its own path
    // (still eager-unlink, still no hook).
    return NativeAssets.bindPackagedAssetsNoHook(bindJar);
  }

  /**
   * Strict entry-record validation: exact top-level keys, schema 1, io
   * true, non-empty declaring module, and the EXACT fixed home-unit
   * {@code :Main.main} root identity (binding, one valid home unit --
   * the default {@code main} or a single named {@code -this-unit-id}
   * unit, module :Main, name main, ns v; no ord, no extra keys).
   * Mutated metadata can therefore never redirect the launcher at a
   * different binding (such as the raw user action) and bypass the
   * recorded runMainIO wrapper: the {@code Linker} still resolves the
   * identity only in the manifest of that same unit and declaring
   * module. Null when valid, else the specific reason.
   */
  static String checkEntryRecord(Map<String, Object> record) {
    // Single-probe fast path (w278-s4d): fetch each expected value once.
    // A size-4 record whose four expected values are all present holds
    // exactly the expected keys (pigeonhole), so no containsKey probes
    // are paid on the happy path; any null (missing key or JSON null)
    // falls through to the cold refusal builders below, which keep the
    // byte-identical key-set diagnostics.
    Object schemaV = record.size() == 4 ? record.get("schema") : null;
    Object ioV = record.size() == 4 ? record.get("io") : null;
    Object dmV = record.size() == 4 ? record.get("declaring_module") : null;
    Object entryV = record.size() == 4 ? record.get("entry") : null;
    if (schemaV == null || ioV == null || dmV == null || entryV == null) {
      // A present-but-null value with exact keys keeps the original
      // per-field refusal below; only a wrong key set is reported here.
      if (record.size() != 4
          || !record.containsKey("declaring_module")
          || !record.containsKey("entry")
          || !record.containsKey("io")
          || !record.containsKey("schema")) {
        return coldTopLevelKeysRefusal(record);
      }
    }
    if (!(schemaV instanceof Integer schema) || schema != 1) {
      return "schema must be 1";
    }
    if (!(ioV instanceof Boolean io) || !io) {
      return "io must be true";
    }
    if (!(dmV instanceof String dm) || dm.isEmpty()) {
      return "declaring_module must be a non-empty string";
    }
    if (!(entryV instanceof Map)) {
      return "entry must be an object";
    }
    @SuppressWarnings("unchecked")
    Map<String, Object> id = (Map<String, Object>) entryV;
    Object entityV = id.size() == 5 ? id.get("entity") : null;
    Object unitV = id.size() == 5 ? id.get("unit") : null;
    Object moduleV = id.size() == 5 ? id.get("module") : null;
    Object nameV = id.size() == 5 ? id.get("name") : null;
    Object nsV = id.size() == 5 ? id.get("ns") : null;
    if (entityV == null || unitV == null || moduleV == null || nameV == null || nsV == null) {
      if (id.size() != 5
          || !id.containsKey("entity")
          || !id.containsKey("module")
          || !id.containsKey("name")
          || !id.containsKey("ns")
          || !id.containsKey("unit")) {
        return coldEntryKeysRefusal(id);
      }
      return "entry must be the exact main/:Main.main identity";
    }
    if (!"binding".equals(entityV)
        || !validHomeUnit(unitV)
        || !":Main".equals(moduleV)
        || !"main".equals(nameV)
        || !"v".equals(nsV)) {
      return "entry must be the exact main/:Main.main identity";
    }
    return null;
  }

  /**
   * Home-unit grammar shared by the entry record and
   * {@code Linker.rootMain}: a bare unit id whose first character is
   * ASCII alphanumeric or {@code _} and whose remaining characters are
   * ASCII alphanumeric or {@code - . _ +} (the driver
   * {@code -this-unit-id} grammar; {@code main} included). Anything
   * else -- empty, flag-led, whitespace- or path-bearing, non-string --
   * is not a home unit and refuses with the legacy identity diagnostic.
   */
  static boolean validHomeUnit(Object unitV) {
    return unitV instanceof String unit && validHomeUnit(unit);
  }

  static boolean validHomeUnit(String unit) {
    if (unit.isEmpty()) {
      return false;
    }
    for (int i = 0; i < unit.length(); i++) {
      char c = unit.charAt(i);
      boolean alnum = (c >= '0' && c <= '9') || (c >= 'A' && c <= 'Z')
          || (c >= 'a' && c <= 'z');
      if (alnum || c == '_') {
        continue;
      }
      if (i > 0 && (c == '-' || c == '.' || c == '+')) {
        continue;
      }
      return false;
    }
    return true;
  }

  /** Cold top-level key-set refusal (message verbatim from the pre-w278 inline form). */
  private static String coldTopLevelKeysRefusal(Map<String, Object> record) {
    Set<String> expected = Set.of("declaring_module", "entry", "io", "schema");
    Set<String> unexpected = new java.util.TreeSet<>(record.keySet());
    unexpected.removeAll(expected);
    Set<String> missing = new java.util.TreeSet<>(expected);
    missing.removeAll(record.keySet());
    return "top-level keys must be exactly declaring_module/entry/io/schema"
        + " (unexpected " + unexpected + ", missing " + missing + ")";
  }

  /** Cold entry key-set refusal (message verbatim from the pre-w278 inline form). */
  private static String coldEntryKeysRefusal(Map<String, Object> id) {
    Set<String> expected = Set.of("entity", "module", "name", "ns", "unit");
    Set<String> unexpected = new java.util.TreeSet<>(id.keySet());
    unexpected.removeAll(expected);
    return "entry keys must be exactly entity/module/name/ns/unit, unexpected " + unexpected;
  }
}
