// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.driver;

import ghcjvm.compiler.SourceDriver;
import java.util.ArrayList;
import java.util.List;
import java.util.Objects;
import java.util.Optional;

/**
 * Frontend wire for standard GHC profiling flags (Lane 18, CCS Slice 6+1).
 *
 * <p>Recognizes the standard GHC profiling spellings wherever the driver
 * accepts flags — compile-time {@code -prof} and {@code -fprof-auto*} (plus
 * the historical {@code -px} alias for {@code -xc}), {@code -fno-prof*}
 * (last-wins disarm), runtime {@code +RTS -p} / {@code +RTS -xc} and {@code
 * -po} inside {@code +RTS ... -RTS} brackets, and the bare {@code -xc}
 * spelling — and maps them consistently onto the runtime system properties
 * the RTS honors ({@code -Dghcjvm.rts.prof=true}, {@code
 * -Dghcjvm.rts.xc=true}, plus {@code -Dghcjvm.rts.profOutput=...} for {@code
 * -po}; read by {@code ghcjvm.rts.RtsSwitchPoints#applySystemProperties} and
 * {@code ghcjvm.rts.ProfReportEmitter#profOutputPath}) and the backend
 * build-JVM properties the compiler honors ({@code
 * -Dghcjvm.codegen.prof=true} plus {@code
 * -Dghcjvm.codegen.profScope=...}, read at emit time by the
 * attribution gate in the compiler's code generator).
 *
 * <p>The mapping answers the three Lane 18 outcomes: with profiling OFF
 * every mapping is empty and the hook injects no frontend flags, so the
 * default compilation stays byte-identical at zero overhead; {@code -prof}
 * or {@code -fprof-auto*} arms the compile-time entry/exit instrumentation
 * metadata and the runtime {@code .prof} report emission at program exit
 * (via {@code ProfReportEmitter#maybeWriteLiveProfAtExit} once the launched
 * program carries {@code -Dghcjvm.rts.prof=true}); {@code -xc} arms CCS
 * stack traces on uncaught exceptions (via {@code
 * ProfReportEmitter#emitUncaughtToStderr} once the launch carries {@code
 * -Dghcjvm.rts.xc=true}). The frontend still receives every compile-time
 * spelling verbatim, so the pinned GHC reports its own
 * unmeasured-codegen-boundary refusal loudly; this hook injects nothing.
 *
 * <p>Fail-closed rules: an invalid {@code -p...} token (anything starting
 * with {@code -p} that is not {@code -prof}, {@code -px}, {@code -po*}, or a
 * value-flag head the driver consumes with its value, such as {@code
 * -package}), a {@code -po} with an empty or missing path, and a
 * conflicting {@code -po} output path with
 * profiling never armed (bare or {@code +RTS}-wrapped, including a path
 * orphaned by a later {@code -fno-prof*} disarm) all throw {@link
 * IllegalArgumentException} from {@link #parse}; the {@link
 * #beforeFrontend} gate turns that into an attributed {@link
 * DriverPhaseHooks.HookRefusal}, so a bound hook refuses the build before
 * resource discovery and publishes nothing. Unrecognized non-profiling
 * tokens (other RTS flags such as {@code -N4}, machine flags, unknown
 * {@code -d}/{@code -f}/{@code -W}/{@code -X} shapes) are ignored here:
 * their owners validate them.
 *
 * <p>The adapter is immutable and thread-safe: one instance may be shared
 * across worker threads, and a long-lived daemon binds a fresh instance
 * per build via {@link #fromRequest}.
 */
public final class CcsPhaseHookAdapter implements DriverPhaseHooks {
  /**
   * Parsed frontend profiling request. {@code prof} arms {@code .prof}
   * attribution, {@code xc} arms {@code -xc} exception traces, {@code
   * fprofAuto} records that a {@code -fprof-auto*} compile flag was seen
   * (codegen emission: the backend build JVM is armed via {@link
   * #compileJvmArgs}), {@code profAutoScope} records <em>which</em> {@code
   * -fprof-auto*} variant won last-wins, and {@code profOutput} is the
   * {@code -po} output path, or null for the default.
   */
  public record CcsFrontendOptions(
      boolean prof, boolean xc, boolean fprofAuto, ProfAutoScope profAutoScope, String profOutput) {}

  /**
   * Auto-SCC granularity of one {@code -fprof-auto*} token.
   *
   * <p>Mirrors the pinned GHC spellings one-to-one: {@code -fprof-auto}
   * annotates all bindings, {@code -fprof-auto-top} top-level bindings
   * only, {@code -fprof-auto-exported} exported bindings, {@code
   * -fprof-auto-calls} call sites; {@code NONE} means no auto variant is
   * armed (never seen, or disarmed last-wins by {@code -fno-prof*}).
   * Unknown {@code -fprof-auto*} suffixes still parse permissively as
   * {@link #ALL}; only {@code -fno-prof*} disarms. The pinned frontend
   * performs the actual annotation scoping; this layer records the intent
   * and publishes it to the backend build JVM via {@link
   * #compileJvmScopeArgs}.
   */
  public enum ProfAutoScope {
    NONE,
    TOP,
    EXPORTED,
    CALLS,
    ALL,
  }

  private final CcsFrontendOptions options;

  // AB3: single-pass driver scans resolve the auto-SCC granularity
  // through one shared static table instead of a per-call switch. The
  // mapping is identical: exact spellings hit, anything else is ALL.
  private static final java.util.Map<String, ProfAutoScope> SCOPE_TABLE = java.util.Map.of(
      "-fprof-auto-top", ProfAutoScope.TOP,
      "-fprof-auto-exported", ProfAutoScope.EXPORTED,
      "-fprof-auto-calls", ProfAutoScope.CALLS);

  private CcsPhaseHookAdapter(CcsFrontendOptions options) {
    this.options = Objects.requireNonNull(options, "options");
  }

  /** The parsed options this adapter carries. */
  public CcsFrontendOptions options() {
    return options;
  }

  /** True when this adapter arms {@code .prof} attribution. */
  public boolean profilingArmed() {
    return options.prof();
  }

  /** True when this adapter arms {@code -xc} exception traces. */
  public boolean xcArmed() {
    return options.xc();
  }

  /**
   * Wraps already-validated options into an adapter. Null options fail
   * closed loudly.
   */
  public static CcsPhaseHookAdapter of(CcsFrontendOptions options) {
    return new CcsPhaseHookAdapter(options);
  }

  /**
   * Builds the pass-through identity: every gate passes, no mapping is
   * armed, and the default compilation path stays byte-identical.
   */
  public static CcsPhaseHookAdapter disabled() {
    return new CcsPhaseHookAdapter(
        new CcsFrontendOptions(false, false, false, ProfAutoScope.NONE, null));
  }

  /**
   * Parses one request's frontend flags into an adapter. Invalid or
   * conflicting profiling spellings fail closed via {@link
   * IllegalArgumentException}.
   */
  public static CcsPhaseHookAdapter fromRequest(SourceDriver.Request request) {
    Objects.requireNonNull(request, "request");
    return of(parse(request.extraFrontendArgs()));
  }

  /**
   * Recognizes the standard profiling tokens in a raw frontend-args list
   * (both bare spellings and {@code +RTS ... -RTS} wrapped runs). Null
   * input fails closed loudly.
   *
   * @throws IllegalArgumentException on an invalid {@code -p...} token,
   *     an empty or missing {@code -po} path, or a {@code -po} path with
   *     profiling never armed. Bracket ends follow pinned
   *     {@code RtsFlags.c}: EOF implicitly ends a {@code +RTS} bracket,
   *     {@code --RTS}/{@code --} end RTS parsing for good.
   */
  public static CcsFrontendOptions parse(List<String> args) {
    if (args == null) {
      throw new IllegalArgumentException("profiling args must not be null");
    }
    boolean prof = false;
    boolean xc = false;
    boolean fprofAuto = false;
    ProfAutoScope scope = ProfAutoScope.NONE;
    String out = null;
    for (int i = 0; i < args.size(); i++) {
      String a = args.get(i);
      if (a == null) {
        continue;
      }
      if (a.equals("+RTS")) {
        int end = i + 1;
        while (end < args.size()
            && !"-RTS".equals(args.get(end))
            && !"--RTS".equals(args.get(end))
            && !"--".equals(args.get(end))) {
          end++;
        }
        // EOF implicitly ends the bracket (pinned RtsFlags.c): a lone
        // +RTS is an empty RTS run, never an error. --RTS/-- after the
        // bracket end all RTS parsing (handled below).
        for (int j = i + 1; j < end; j++) {
          String r = args.get(j);
          if (r == null) {
            continue;
          }
          switch (r) {
            case "-p", "-prof" -> prof = true;
            case "-xc" -> xc = true;
            default -> {
              if (r.startsWith("-fprof-auto")) {
                fprofAuto = true;
                scope = scopeOf(r);
              } else if (r.equals("-po")) {
                if (j + 1 >= end || args.get(j + 1) == null || args.get(j + 1).isEmpty()) {
                  throw new IllegalArgumentException("-po needs a non-empty path");
                }
                out = args.get(++j);
              } else if (r.startsWith("-po")) {
                String path = r.substring(3);
                if (path.isEmpty()) {
                  throw new IllegalArgumentException("-po needs a non-empty path");
                }
                out = path;
              } else if (r.startsWith("-p")) {
                throw new IllegalArgumentException("unknown profiling option: " + r);
              }
              // Any other RTS token belongs to another consumer.
            }
          }
        }
        if (end < args.size() && ("--RTS".equals(args.get(end)) || "--".equals(args.get(end)))) {
          // --RTS (final) and -- both end RTS parsing for good; the
          // remaining tokens are program arguments, never profiles.
          break;
        }
        i = end;
        continue;
      }
      if (a.equals("--RTS")) {
        // Final terminator outside a bracket: rest are program args.
        break;
      }
      if (a.equals("-RTS")) {
        // A lone -RTS closes no bracket; GHC accepts it. Not ours.
        continue;
      }
      if (SourceDriver.FRONTEND_VALUE_FLAGS.contains(a)) {
        // A value flag consumes its value: the value is never a
        // profiling token, even when dash-led (e.g. -package -p).
        i++;
        continue;
      }
      // AB3: the '=' scan runs once per token; the old shape scanned
      // twice (once to test, once to split) for an O(2N) token walk.
      int eq = a.indexOf('=');
      if (eq >= 0 && SourceDriver.FRONTEND_VALUE_FLAGS.contains(a.substring(0, eq))) {
        continue;
      }
      if ((a.startsWith("-opt") && a.length() > 4 && a.indexOf('=') < 0)) {
        // -optc <value>: the value rides along, never parsed.
        i++;
        continue;
      }
      switch (a) {
        case "-prof" -> prof = true;
        case "-px", "-xc" -> xc = true;
        default -> {
          if (a.startsWith("-fno-prof")) {
            // Last-wins disarm: -fno-prof* after -prof (or before;
            // order decides) leaves profiling off.
            prof = false;
            fprofAuto = false;
            scope = ProfAutoScope.NONE;
          } else if (a.startsWith("-fprof-auto")) {
            fprofAuto = true;
            scope = scopeOf(a);
          } else if (a.equals("-po")) {
            if (i + 1 >= args.size() || args.get(i + 1) == null || args.get(i + 1).isEmpty()) {
              throw new IllegalArgumentException("-po needs a non-empty path");
            }
            out = args.get(++i);
          } else if (a.startsWith("-po") && a.length() > 3) {
            out = a.substring(3);
          } else if (a.startsWith("-p")) {
            throw new IllegalArgumentException("unknown profiling option: " + a);
          }
          // Any other token belongs to another consumer.
        }
      }
    }
    if (out != null && out.isEmpty()) {
      throw new IllegalArgumentException("-po needs a non-empty path");
    }
    if (out != null && !prof) {
      throw new IllegalArgumentException(
          "-po " + out + " without -prof: no report would be written; refusing");
    }
    return new CcsFrontendOptions(prof, xc, fprofAuto, scope, out);
  }

  /**
   * Granularity of one {@code -fprof-auto*} token. Exact spellings map
   * one-to-one; any other {@code -fprof-auto*} suffix parses
   * permissively as {@link ProfAutoScope#ALL}, preserving acceptance;
   * only {@code -fno-prof*} disarms.
   */
  static ProfAutoScope scopeOf(String token) {
    return SCOPE_TABLE.getOrDefault(token, ProfAutoScope.ALL);
  }

  /**
   * Maps parsed options onto the runtime JVM system properties the RTS
   * honors ({@code -Dghcjvm.rts.prof=true}, {@code
   * -Dghcjvm.rts.xc=true}, plus {@code -Dghcjvm.rts.profOutput=...} for
   * {@code -po}, read at the {@code +RTS -p} at-exit seam). Empty unless
   * profiling was requested, so non-profiling launches stay
   * byte-identical. Null options fail closed loudly.
   */
  public static List<String> runtimeJvmArgs(CcsFrontendOptions opts) {
    Objects.requireNonNull(opts, "profiling options");
    List<String> argv = new ArrayList<>(3);
    if (opts.prof()) {
      argv.add("-Dghcjvm.rts.prof=true");
    }
    if (opts.xc()) {
      argv.add("-Dghcjvm.rts.xc=true");
    }
    if (opts.prof() && opts.profOutput() != null) {
      argv.add("-Dghcjvm.rts.profOutput=" + opts.profOutput());
    }
    return List.copyOf(argv);
  }

  /** The runtime JVM properties for this adapter's own options. */
  public List<String> runtimeJvmArgs() {
    return runtimeJvmArgs(options);
  }

  /**
   * Maps parsed options onto the backend build-JVM system properties the
   * compiler honors ({@code -Dghcjvm.codegen.prof=true}, read at emit
   * time by the entry/exit instrumentation gate). Armed exactly when
   * compile-time profiling was requested ({@code -prof} or {@code
   * -fprof-auto*}); empty otherwise, so non-profiling backend argv stays
   * byte-identical. Null options fail closed loudly.
   */
  public static List<String> compileJvmArgs(CcsFrontendOptions opts) {
    Objects.requireNonNull(opts, "profiling options");
    if (opts.prof() || opts.fprofAuto()) {
      return List.of("-Dghcjvm.codegen.prof=true");
    }
    return List.of();
  }

  /** The backend build-JVM properties for this adapter's own options. */
  public List<String> compileJvmArgs() {
    return compileJvmArgs(options);
  }

  /**
   * Maps raw frontend args onto backend build-JVM args in one step.
   * Invalid or conflicting profiling spellings arm nothing (the {@link
   * #beforeFrontend} gate already refused the build before any stage
   * runs); a null input likewise arms nothing.
   */
  public static List<String> compileJvmArgsFor(List<String> frontendArgs) {
    if (frontendArgs == null) {
      return List.of();
    }
    try {
      return compileJvmArgs(parse(frontendArgs));
    } catch (IllegalArgumentException e) {
      return List.of();
    }
  }

  /**
   * Maps parsed options onto the backend build-JVM property carrying the
   * auto-SCC granularity ({@code -Dghcjvm.codegen.profScope=...}, read at
   * emit time by the compiler). Armed exactly when the compile gate is
   * armed ({@code -prof} or {@code -fprof-auto*}); empty otherwise, so
   * non-profiling backend argv stays byte-identical. Null options fail
   * closed loudly. A bare {@code -prof} (no auto variant) publishes
   * {@code none}: the pinned frontend performs the actual annotation
   * scoping, and no auto scope was requested.
   */
  public static List<String> compileJvmScopeArgs(CcsFrontendOptions opts) {
    Objects.requireNonNull(opts, "profiling options");
    if (!(opts.prof() || opts.fprofAuto())) {
      return List.of();
    }
    // Literal (not a code-generator reference): code generation lives in
    // a sibling package, and the property is read by name at emit time.
    return List.of("-Dghcjvm.codegen.profScope="
        + opts.profAutoScope().name().toLowerCase(java.util.Locale.ROOT));
  }

  /** The backend build-JVM scope property for this adapter's own options. */
  public List<String> compileJvmScopeArgs() {
    return compileJvmScopeArgs(options);
  }

  /**
   * Maps raw frontend args onto the backend scope property in one step.
   * Invalid or conflicting profiling spellings arm nothing (the {@link
   * #beforeFrontend} gate already refused the build); a null input
   * likewise arms nothing.
   */
  public static List<String> compileJvmScopeArgsFor(List<String> frontendArgs) {
    if (frontendArgs == null) {
      return List.of();
    }
    try {
      return compileJvmScopeArgs(parse(frontendArgs));
    } catch (IllegalArgumentException e) {
      return List.of();
    }
  }

  /**
   * Pre-frontend gate: validates the request's frontend flags and fails
   * closed with attribution on invalid or conflicting profiling
   * spellings, before resource discovery. Injects nothing either way.
   */
  @Override
  public Optional<HookRefusal> beforeFrontend(FrontendStageContext context) {
    Objects.requireNonNull(context, "context");
    try {
      parse(context.request().extraFrontendArgs());
    } catch (IllegalArgumentException e) {
      return Optional.of(new HookRefusal("beforeFrontend", e.getMessage()));
    }
    return Optional.empty();
  }

  /**
   * The adapter injects no frontend flags either way, so the frontend
   * argv stays byte-identical with or without profiling.
   */
  @Override
  public List<String> extraFrontendArgs() {
    return List.of();
  }
}
