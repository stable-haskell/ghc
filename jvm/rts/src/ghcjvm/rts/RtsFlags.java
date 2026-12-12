// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * Pinned {@code +RTS} bracket parsing for the shapes this target executes
 * (w273-s3c: testsuite {@code T12870a/d/g}, {@code T14497-compact} and
 * {@code traceEvent} died with ``bad exit code (2)``).
 *
 * <p>Root cause: these tests pass run options to the <em>program</em>
 * ({@code +RTS -G2 -RTS arg1 --RTS +RTS arg2}, {@code +RTS -c -RTS},
 * {@code +RTS -ls -RTS}, {@code GHCRTS=-G7}). The unpackaged {@link Main}
 * lane rejected every trailing token past {@code PROGRAM.jar Module.entry}
 * as a usage error (exit 2) and captured an always-empty program argv, so
 * {@code getArgs} could never observe the post-{@code -RTS} arguments; the
 * packaged {@link JarMain} lane likewise never honoured {@code -l} (the
 * {@link StartupEvents#initEventLogging} gate had no production caller),
 * {@code -c}, {@code -G} from {@code GHCRTS}, or their
 * {@code -Dghcjvm.rts.*} launch-property spellings.
 *
 * <p>Bracket semantics mirror pinned GHC 9.14 {@code rts/RtsFlags.c}
 * ({@code parseRtsFlags}): tokens toggle RTS mode at {@code +RTS} /
 * {@code -RTS} (a lone {@code -RTS} is consumed), {@code --RTS} ends RTS
 * parsing for good, {@code --} ends it and passes through itself, and EOF
 * implicitly ends a bracket. Source order is baked rtsopts, then
 * {@code GHCRTS}, then the command line: later sources override earlier
 * ones, so launch properties (the baked tier) run first, then
 * {@link #applyEnv}, then {@link #parse}.
 *
 * <p>Executed shapes (everything else refuses fail-closed, never silently
 * dropped): {@code -G<n>} generations (pinned default 2, minimum 1);
 * {@code -c[<threshold>]} compacting GC (acknowledged: HotSpot owns
 * collection and compact regions are simulated objects here, so the flag
 * is observably a no-op beyond {@link #compactGc()}); {@code -B} ring-bell
 * (pinned case {@code 'B'} sets {@code GcFlags.ringBell}; acknowledged
 * beyond {@link #ringBell()}, repeated tokens accepted as in
 * {@code rtsflags002}); {@code -l<styles>} eventlog (enables the
 * {@link TraceSink} user-event gate, the native {@code -ls} lane);
 * {@code -A<size>} allocation area (acknowledged and dropped, same
 * HotSpot rationale as {@code -G}); {@code -N[<n>]} capabilities
 * (bare = host processors, {@code 0} refuses); {@code -K<size>} stack,
 * {@code -M<size>} max heap, {@code -H<size>} initial heap,
 * {@code -I<size>} idle GC and {@code -O<size>} old-gen sizes decoded
 * via pinned {@code decodeSize} (digits + optional {@code w/k/m/g}
 * suffix) and acknowledged (host JVM owns physical memory; the
 * {@code -Dghcjvm.rts.stackLimit} lane still owns slot limits);
 * {@code -s[<file>]} / {@code -t[<file>]} stats/timing files (attached
 * arg only, empty = stderr); {@code -v<n>} verbosity; {@code -D[<file>]}
 * debug output. W295-p03: profiling shapes {@code -p}/{@code -prof},
 * {@code -po[<file>]} (separate-token form consumes the next token),
 * {@code -xc} and {@code -fprof-auto*} now parse here too (previously
 * exit-2 ``unsupported``: neither lane called
 * {@code ProfReportEmitter.parseRtsArgs}) and arm the same
 * {@link RtsSwitchPoints} gates via {@link ProfReportEmitter#apply};
 * heap-profiling shapes {@code -h[<file>]}, {@code -hp}, {@code -hd},
 * {@code -hy<n>}, {@code -hc}, {@code -hr}, {@code -ha}, {@code -hb}
 * are acknowledged and recorded (host/JFR owns heap sampling).
 *
 * <p>Note [W298 Rtsopts Policy]
 *
 * <p>T12870a/d died rc=5 ({@code REFUSED: RtsFlags unsupported RTS flag}):
 * the baked {@code -rtsopts[=<policy>]} mode (pinned GHC
 * {@code rts/RtsFlags.c} {@code parseRtsFlags} + {@code -rtsopts}: bare =
 * {@code all}, then {@code some}/{@code none}/{@code ignore}/
 * {@code ignoreAll}) had no runtime policy here, so every {@code +RTS}
 * bracket was parsed as flags regardless of the compiled-in mode. The
 * mode arrives as the launch property {@code -Dghcjvm.rts.rtsopts=<policy>}
 * (the baked tier, applied first) or as a {@code -rtsopts[=<policy>]}
 * argv token before any terminator; {@link #rtsoptsMode} defaults to
 * {@code ALL} (the pre-policy lane behaviour every other run relies on).
 * Semantics per pinned GHC: {@code ALL} applies flags as above;
 * {@code SOME} refuses command-line {@code +RTS}/{@code --rts-flag} (only
 * the baked tier applies); {@code NONE} refuses any runtime RTS flags;
 * {@code IGNORE} consumes brackets and {@code --rts-flag} pairs without
 * applying them (and ignores {@code GHCRTS}); {@code IGNORE_ALL} passes
 * every remaining token through verbatim as a program argument (the
 * baked tier from launch properties still applies, T12870h). The single
 * explicit carrier {@code --rts-flag <flag>} applies one RTS flag
 * without a bracket in {@code ALL} mode. Unknown policies, dangling or
 * empty {@code --rts-flag} values, and disallowed carriers refuse
 * fail-closed; a refusal never silently mutates the mode.
 *
 * <p>Both lanes apply the same pinned order: {@link JarMain} honours
 * {@link #applyLaunchProperties} ({@code -Dghcjvm.rts.eventlog},
 * {@code -Dghcjvm.rts.generations}, {@code -Dghcjvm.rts.compactGc},
 * {@code -Dghcjvm.rts.ringBell}; the baked {@code -with-rtsopts} tier —
 * so {@code GHCRTS=-G7} overrides a baked {@code -G3}, T12870g), then
 * {@link #applyEnv}, then bracket-parses argv and captures only the
 * remaining program args (T12870a/d, T2047, T14497-compact).
 */
public final class RtsFlags {
  private RtsFlags() {}

  /** Pinned default {@code GcFlags.generations}. */
  static final int DEFAULT_GENERATIONS = 2;

  private static volatile int generations = DEFAULT_GENERATIONS;
  private static volatile boolean traceUser;
  private static volatile String eventlogStyles = "";

  /**
   * W286-e15: the three boolean flags packed into one volatile word.
   * Launch parsing is single-threaded, so a bit OR / AND-NOT is a visible
   * atomic step and the getters can never observe a torn intermediate
   * state across fields (previously three separate volatile booleans).
   * The steady state is the {@code static final} zero word — every flag
   * off, generations at {@link #DEFAULT_GENERATIONS} — so a packed read
   * is a single plain load decoding to all-false.
   */
  static final int FLAG_COMPACT_GC = 1;
  static final int FLAG_RING_BELL = 2;
  static final int FLAG_EVENTLOG = 4;
  static final int FLAG_PROFILING = 8;
  static final int FLAG_XC = 16;
  static final int FLAG_HEAP_PROF = 32;
  static final int FLAG_FPROF_AUTO = 64;
  private static volatile int flags;

  /** W295-p03: {@code -N} capabilities; 0 = unset (host processors). */
  private static volatile int capabilities;

  /** W295-p03: decoded {@code -K/-M/-H/-I/-O} sizes in bytes; 0 = unset. */
  private static volatile long stackSizeBytes;
  private static volatile long maxHeapSizeBytes;
  private static volatile long initialHeapSizeBytes;
  private static volatile long idleGcBytes;
  private static volatile long oldGenBytes;

  /** W295-p03: attached {@code -s/-t/-D/-po} files; null = unset, "" = stderr. */
  private static volatile String statsFile;
  private static volatile String timingFile;
  private static volatile String debugFile;
  private static volatile String profOutput;
  private static volatile String heapProfFile = "";

  /** W295-p03: {@code -v<n>} verbosity (pinned default 0). */
  private static volatile int verbosity;

  /**
   * W298: baked {@code -rtsopts} policy (pinned {@code RtsOpts}):
   * bare {@code -rtsopts} is {@code ALL}; the default (no baked policy)
   * is {@code ALL}, preserving the pre-policy lane behaviour.
   */
  enum RtsoptsMode { ALL, SOME, NONE, IGNORE, IGNORE_ALL }

  private static volatile RtsoptsMode rtsoptsMode = RtsoptsMode.ALL;

  /** Current baked {@code -rtsopts} policy (see Note [W298 Rtsopts Policy]). */
  static RtsoptsMode rtsoptsMode() {
    return rtsoptsMode;
  }

  /** Canonical GHC spelling of {@link #rtsoptsMode()} ({@code "all"} when unset). */
  static String rtsoptsPolicy() {
    return switch (rtsoptsMode()) {
      case SOME -> "some";
      case NONE -> "none";
      case IGNORE -> "ignore";
      case IGNORE_ALL -> "ignoreAll";
      case ALL -> "all";
    };
  }

  /** Total {@code -rtsopts} policy parser; unknown spellings refuse. */
  private static RtsoptsMode parseRtsoptsPolicy(String value, String tok) {
    return switch (value) {
      case "all" -> RtsoptsMode.ALL;
      case "some" -> RtsoptsMode.SOME;
      case "none" -> RtsoptsMode.NONE;
      case "ignore" -> RtsoptsMode.IGNORE;
      case "ignoreAll" -> RtsoptsMode.IGNORE_ALL;
      default -> throw refuse("bad rtsopts policy in " + tok);
    };
  }

  /**
   * W286-e15 one-shot launch snapshots: system properties and the
   * {@code GHCRTS} environment are immutable inputs to process startup,
   * so after a successful apply the no-arg entry points are a single
   * volatile read. A refusal never latches (the caller may fix the
   * value and retry); {@link #resetForTest} clears both guards. The
   * {@link #applyEnv(String)} test seam stays unguarded by design.
   */
  private static volatile boolean launchPropertiesApplied;
  private static volatile boolean envApplied;

  /** Current {@code -G<n>} generations value (pinned default {@link #DEFAULT_GENERATIONS}). */
  static int generations() {
    return generations;
  }

  /** Whether {@code -c} (compacting GC) was requested; execution is HotSpot-owned. */
  static boolean compactGc() {
    return (flags & FLAG_COMPACT_GC) != 0;
  }

  /** Whether {@code -B} (ring bell on heap overflow) was requested. */
  static boolean ringBell() {
    return (flags & FLAG_RING_BELL) != 0;
  }

  /** Whether any {@code -l<styles>} (or the eventlog launch property) armed the gate. */
  static boolean eventlogEnabled() {
    return (flags & FLAG_EVENTLOG) != 0;
  }

  private static void setFlag(int bit, boolean on) {
    flags = on ? flags | bit : flags & ~bit;
  }

  /** Eventlog style letters from the last {@code -l<styles>} (empty when none). */
  static String eventlogStyles() {
    return eventlogStyles;
  }

  /** {@code -N<n>} capabilities; host processor count when unset or bare {@code -N}. */
  static int capabilities() {
    int n = capabilities;
    return n > 0 ? n : Runtime.getRuntime().availableProcessors();
  }

  /** Decoded {@code -K<size>} stack bytes (0 when unset; acknowledged only). */
  static long stackSizeBytes() { return stackSizeBytes; }

  /** Decoded {@code -M<size>} max-heap bytes (0 when unset; acknowledged only). */
  static long maxHeapSizeBytes() { return maxHeapSizeBytes; }

  /** Decoded {@code -H<size>} initial-heap bytes (0 when unset; acknowledged only). */
  static long initialHeapSizeBytes() { return initialHeapSizeBytes; }

  /** Decoded {@code -I<size>} idle-GC bytes (0 when unset; acknowledged only). */
  static long idleGcBytes() { return idleGcBytes; }

  /** Decoded {@code -O<size>} old-gen bytes (0 when unset; acknowledged only). */
  static long oldGenBytes() { return oldGenBytes; }

  /** Attached {@code -s} stats file; null unset, "" = stderr. */
  static String statsFile() { return statsFile; }

  /** Attached {@code -t} timing file; null unset, "" = stderr. */
  static String timingFile() { return timingFile; }

  /** Attached {@code -D} debug file; null unset, "" = stderr. */
  static String debugFile() { return debugFile; }

  /** {@code -po} report file; null unset (exit seam keeps its own lane). */
  static String profOutput() { return profOutput; }

  /** Whether {@code -p}/{@code -prof} armed CCS profiling. */
  static boolean profiling() { return (flags & FLAG_PROFILING) != 0; }

  /** Whether {@code -xc} armed exception traces. */
  static boolean exceptionTrace() { return (flags & FLAG_XC) != 0; }

  /** Whether any {@code -fprof-auto*} token was seen (recognition only). */
  static boolean fprofAuto() { return (flags & FLAG_FPROF_AUTO) != 0; }

  /** Whether any heap-profiling {@code -h*} shape was requested. */
  static boolean heapProfiling() { return (flags & FLAG_HEAP_PROF) != 0; }

  /** Heap-profiling file from {@code -h<file>} ("" = default/stderr). */
  static String heapProfFile() { return heapProfFile; }

  /** {@code -v<n>} verbosity (0 = pinned default). */
  static int verbosity() { return verbosity; }

  /**
   * Parses {@code args} with pinned bracket semantics, applies every RTS
   * flag inside brackets, and returns the remaining program arguments in
   * order. Unknown or malformed in-bracket tokens refuse with
   * {@code IllegalStateException} ({@code REFUSED: ...}); no flag is ever
   * silently dropped.
   */
  static List<String> parse(List<String> args) {
    if (args == null) {
      throw new IllegalStateException("REFUSED: RtsFlags.parse with null args");
    }
    List<String> prog = new ArrayList<>();
    boolean rtsMode = false;
    boolean ignoreBracket = false;
    int i = 0;
    while (i < args.size()) {
      String tok = args.get(i++);
      if (tok == null) {
        throw new IllegalStateException("REFUSED: RtsFlags.parse with null arg");
      }
      // W298 (See Note [W298 Rtsopts Policy]): ignoreAll passes every
      // remaining token through verbatim, exactly like pinned GHC with
      // -rtsopts=ignoreAll (no +RTS recognition at all).
      if (rtsoptsMode == RtsoptsMode.IGNORE_ALL) {
        prog.add(tok);
        continue;
      }
      if ("--RTS".equals(tok)) {
        prog.addAll(args.subList(i, args.size()));
        break;
      }
      if ("--".equals(tok)) {
        prog.add(tok);
        prog.addAll(args.subList(i, args.size()));
        break;
      }
      if (tok.equals("-rtsopts") || tok.startsWith("-rtsopts=")) {
        rtsoptsMode = tok.equals("-rtsopts") ? RtsoptsMode.ALL
            : parseRtsoptsPolicy(tok.substring("-rtsopts=".length()), tok);
        continue;
      }
      if ("--rts-flag".equals(tok)) {
        // W298: single explicit RTS-flag carrier (no bracket needed).
        if (rtsoptsMode == RtsoptsMode.NONE || rtsoptsMode == RtsoptsMode.SOME) {
          throw refuse("--rts-flag not allowed under -rtsopts=" + rtsoptsPolicy());
        }
        if (i >= args.size() || args.get(i) == null || args.get(i).isEmpty()) {
          throw refuse("--rts-flag needs a non-empty flag");
        }
        String flagTok = args.get(i++);
        if (rtsoptsMode == RtsoptsMode.IGNORE) {
          continue;
        }
        if (flagTok.equals("-po")) {
          if (i >= args.size() || args.get(i) == null || args.get(i).isEmpty()) {
            throw refuse("-po needs a non-empty file");
          }
          profOutput = args.get(i++);
        } else {
          applyFlag(flagTok);
        }
        continue;
      }
      if ("+RTS".equals(tok)) {
        if (rtsoptsMode == RtsoptsMode.NONE || rtsoptsMode == RtsoptsMode.SOME) {
          throw refuse("+RTS not allowed under -rtsopts=" + rtsoptsPolicy());
        }
        ignoreBracket = rtsoptsMode == RtsoptsMode.IGNORE;
        rtsMode = true;
        continue;
      }
      if ("-RTS".equals(tok)) {
        rtsMode = false;
        ignoreBracket = false;
        continue;
      }
      if (rtsMode && tok.equals("-po")) {
        // W295-p03: separate-token -po consumes the next arg (mirrors
        // ProfReportEmitter.parseRtsArgs); dangling/null/empty refuses.
        if (i >= args.size() || args.get(i) == null || args.get(i).isEmpty()) {
          throw refuse("-po needs a non-empty file");
        }
        String poFile = args.get(i++);
        if (!ignoreBracket) {
          profOutput = poFile;
        }
      } else if (rtsMode) {
        if (!ignoreBracket) {
          applyFlag(tok);
        }
      } else {
        prog.add(tok);
      }
    }
    return prog;
  }

  /**
   * Applies the whitespace-split {@code GHCRTS} environment value (bracket
   * markers are not expected there; a {@code +RTS}/{@code -RTS} token is
   * consumed as a mode toggle by {@link #parse} semantics on the split
   * list). Empty or absent env applies nothing. Call before {@link #parse}
   * so command-line flags override the environment, as pinned.
   */
  static void applyEnv() {
    if (envApplied) {
      return;
    }
    // W298: GHCRTS is a runtime RTS-flag source, so the ignore modes
    // skip it entirely (pinned GHC: -rtsopts=ignore/ignoreAll ignore
    // GHCRTS; the baked tier still applies, T12870h).
    if (rtsoptsMode == RtsoptsMode.IGNORE || rtsoptsMode == RtsoptsMode.IGNORE_ALL) {
      envApplied = true;
      return;
    }
    applyEnv(System.getenv("GHCRTS"));
    envApplied = true;
  }

  /** Test seam for {@link #applyEnv()}: applies one raw env value. */
  static void applyEnv(String ghcrts) {
    if (ghcrts == null || ghcrts.isBlank()) {
      return;
    }
    List<String> toks = new ArrayList<>();
    for (String t : ghcrts.trim().split("\\s+")) {
      if (!t.isEmpty()) {
        toks.add(t);
      }
    }
    // Reuse bracket parsing: a bare flag list parses as program args, so
    // route through a synthetic bracket to apply them as RTS flags.
    List<String> rest = new ArrayList<>();
    rest.add("+RTS");
    rest.addAll(toks);
    rest.add("-RTS");
    List<String> prog = parse(rest);
    if (!prog.isEmpty()) {
      throw new IllegalStateException("REFUSED: GHCRTS program tokens " + prog);
    }
  }

  /**
   * Honours the wrapper-translated launch properties
   * {@code -Dghcjvm.rts.eventlog=true},
   * {@code -Dghcjvm.rts.generations=<n>},
   * {@code -Dghcjvm.rts.compactGc=true} and
   * {@code -Dghcjvm.rts.ringBell=true} (the baked tier; see class doc).
   * Malformed values refuse fail-closed.
   */
  static void applyLaunchProperties() {
    if (launchPropertiesApplied) {
      return;
    }
    String rtsopts = System.getProperty("ghcjvm.rts.rtsopts");
    if (rtsopts != null) {
      rtsoptsMode = parseRtsoptsPolicy(rtsopts, "-Dghcjvm.rts.rtsopts=" + rtsopts);
    }
    String gens = System.getProperty("ghcjvm.rts.generations");
    if (gens != null) {
      generations = parseGenerations(gens, "-Dghcjvm.rts.generations");
    }
    String caps = System.getProperty("ghcjvm.rts.capabilities");
    if (caps != null) {
      capabilities = parseCapabilities(caps, "-Dghcjvm.rts.capabilities");
    }
    String compact = System.getProperty("ghcjvm.rts.compactGc");
    if (compact != null) {
      setFlag(FLAG_COMPACT_GC, parseBoolProp(compact, "compactGc"));
    }
    String bell = System.getProperty("ghcjvm.rts.ringBell");
    if (bell != null) {
      setFlag(FLAG_RING_BELL, parseBoolProp(bell, "ringBell"));
    }
    String ev = System.getProperty("ghcjvm.rts.eventlog");
    if (ev != null && !"false".equals(ev)) {
      if (!"true".equals(ev)) {
        throw refuse("bad -Dghcjvm.rts.eventlog value " + ev);
      }
      enableEventlog("");
    }
    // Reached only on a fully successful apply: a refusal above leaves
    // the guard clear so a corrected value can be retried.
    launchPropertiesApplied = true;
  }

  /** Applies one in-bracket RTS token; unknown shapes refuse. */
  private static void applyFlag(String tok) {
    if (tok.startsWith("-G")) {
      generations = parseGenerations(tok.substring(2), tok);
    } else if (tok.startsWith("-B")) {
      // Pinned case 'B' (ringBell): rest, if any, must repeat 'B' only.
      for (int k = 2; k < tok.length(); k++) {
        if (tok.charAt(k) != 'B') {
          throw refuse("bad ring-bell flag " + tok);
        }
      }
      setFlag(FLAG_RING_BELL, true);
    } else if (tok.startsWith("-c")) {
      String rest = tok.substring(2);
      if (!rest.isEmpty()) {
        double threshold;
        try {
          threshold = Double.parseDouble(rest);
        } catch (NumberFormatException e) {
          throw refuse("bad compact threshold in " + tok);
        }
        // W295-p03: Double.parseDouble accepts NaN/Infinity/negatives;
        // a compact threshold is a finite non-negative fraction.
        if (Double.isNaN(threshold) || Double.isInfinite(threshold) || threshold < 0) {
          throw refuse("bad compact threshold in " + tok);
        }
      }
      setFlag(FLAG_COMPACT_GC, true);
    } else if (tok.startsWith("-l")) {
      String styles = tok.substring(2);
      for (int k = 0; k < styles.length(); k++) {
        if (!Character.isLetter(styles.charAt(k))
            && !(styles.charAt(k) == '-' && k + 1 < styles.length()
                && Character.isLetter(styles.charAt(k + 1)))) {
          throw refuse("bad eventlog styles in " + tok);
        }
      }
      enableEventlog(styles);
    } else if (tok.startsWith("-A") && tok.length() > 2) {
      // Allocation-area GC hint: acknowledged, HotSpot owns collection.
      decodeSize(tok.substring(2), tok);
    } else if (tok.equals("-N")) {
      capabilities = Runtime.getRuntime().availableProcessors();
    } else if (tok.startsWith("-N")) {
      capabilities = parseCapabilities(tok.substring(2), tok);
    } else if (tok.startsWith("-K") && tok.length() > 2) {
      stackSizeBytes = decodeSize(tok.substring(2), tok);
    } else if (tok.startsWith("-M") && tok.length() > 2) {
      maxHeapSizeBytes = decodeSize(tok.substring(2), tok);
    } else if (tok.startsWith("-H") && tok.length() > 2) {
      initialHeapSizeBytes = decodeSize(tok.substring(2), tok);
    } else if (tok.startsWith("-I") && tok.length() > 2) {
      idleGcBytes = decodeSize(tok.substring(2), tok);
    } else if (tok.startsWith("-O") && tok.length() > 2) {
      oldGenBytes = decodeSize(tok.substring(2), tok);
    } else if (tok.startsWith("-s")) {
      statsFile = tok.substring(2);
    } else if (tok.startsWith("-t")) {
      timingFile = tok.substring(2);
    } else if (tok.startsWith("-D")) {
      debugFile = tok.substring(2);
    } else if (tok.startsWith("-v") && tok.length() > 2) {
      verbosity = parseNonNegative(tok.substring(2), tok);
    } else if (tok.equals("-p") || tok.equals("-prof") || tok.equals("-xc")
        || tok.startsWith("-fprof-auto") || (tok.startsWith("-po") && tok.length() > 3)) {
      applyProfToken(tok);
    } else if (isHeapProfToken(tok)) {
      applyHeapProfToken(tok);
    } else {
      throw refuse("unsupported RTS flag " + tok);
    }
  }

  /** W295-p03: one CCS token through the shared ProfReportEmitter parser. */
  private static void applyProfToken(String tok) {
    ProfReportEmitter.RtsProfOptions opts;
    try {
      opts = ProfReportEmitter.parseRtsArgs(List.of(tok));
    } catch (IllegalArgumentException e) {
      throw refuse(e.getMessage());
    }
    if (opts.profOutput() != null) {
      profOutput = opts.profOutput();
    }
    if (opts.prof()) {
      setFlag(FLAG_PROFILING, true);
    }
    if (opts.xc()) {
      setFlag(FLAG_XC, true);
    }
    if (opts.fprofAuto()) {
      setFlag(FLAG_FPROF_AUTO, true);
    }
    // Re-arm merged gates: apply() sets both switches, so a later -xc
    // token must not disarm an earlier -p (and vice versa).
    ProfReportEmitter.apply(new ProfReportEmitter.RtsProfOptions(
        profiling(), exceptionTrace(), fprofAuto(), profOutput));
  }

  /** W295-p03: pinned heap-profiling shapes ({@code -h}/{@code -hp}/...). */
  private static boolean isHeapProfToken(String tok) {
    return tok.startsWith("-h");
  }

  private static void applyHeapProfToken(String tok) {
    switch (tok) {
      case "-hp", "-hd", "-hc", "-hr", "-ha", "-hb" -> heapProfFile = "";
      default -> {
        if (tok.startsWith("-hy")) {
          parseNonNegative(tok.substring(3), tok);
          heapProfFile = "";
        } else {
          heapProfFile = tok.substring(2);
        }
      }
    }
    setFlag(FLAG_HEAP_PROF, true);
  }

  private static int parseCapabilities(String digits, String tok) {
    int n;
    try {
      n = Integer.parseInt(digits);
    } catch (NumberFormatException e) {
      throw refuse("bad capabilities in " + tok);
    }
    if (n < 1) {
      throw refuse("capabilities must be >= 1 in " + tok);
    }
    return n;
  }

  private static int parseNonNegative(String digits, String tok) {
    int n;
    try {
      n = Integer.parseInt(digits);
    } catch (NumberFormatException e) {
      throw refuse("bad integer in " + tok);
    }
    if (n < 0) {
      throw refuse("integer must be >= 0 in " + tok);
    }
    return n;
  }

  static boolean userTraceFlag() {
    return traceUser;
  }

  private static void enableEventlog(String styles) {
    // Pinned read_trace_flags resets the user class on each -l.
    // A minus negates only the next class. 'a' includes user events.
    boolean user = true;
    boolean on = true;
    for (int i = 0; i < styles.length(); ++i) {
      char c = styles.charAt(i);
      if (c == 'a' || c == 'u') {
        user = on;
      }
      on = c != '-';
    }
    eventlogStyles = styles;
    traceUser = user;
    setFlag(FLAG_EVENTLOG, true);
    StartupEvents.initEventLogging(user);
  }

  private static int parseGenerations(String digits, String tok) {
    int n;
    try {
      n = Integer.parseInt(digits);
    } catch (NumberFormatException e) {
      throw refuse("bad generations in " + tok);
    }
    if (n < 1) {
      throw refuse("generations must be >= 1 in " + tok);
    }
    return n;
  }

  /**
   * Pinned {@code decodeSize}: decimal digits + optional unit suffix
   * ({@code w}/{@code W} = 8-byte word, {@code k}/{@code K} = 1024,
   * {@code m}/{@code M} = 1024^2, {@code g}/{@code G} = 1024^3; plain =
   * bytes). W295-p03: the pre-fix shape accepted any single trailing
   * char (``-A12x`` passed); non-unit suffixes and overflow refuse.
   */
  private static long decodeSize(String s, String tok) {
    if (s.isEmpty()) {
      throw refuse("bad size in " + tok);
    }
    long mult = 1;
    int end = s.length();
    switch (s.charAt(end - 1)) {
      case 'w', 'W' -> { mult = 8L; end--; }
      case 'k', 'K' -> { mult = 1024L; end--; }
      case 'm', 'M' -> { mult = 1L << 20; end--; }
      case 'g', 'G' -> { mult = 1L << 30; end--; }
      default -> { }
    }
    if (end == 0) {
      throw refuse("bad size in " + tok);
    }
    for (int k = 0; k < end; k++) {
      if (!Character.isDigit(s.charAt(k))) {
        throw refuse("bad size in " + tok);
      }
    }
    try {
      return Math.multiplyExact(Long.parseLong(s.substring(0, end)), mult);
    } catch (NumberFormatException | ArithmeticException e) {
      throw refuse("bad size in " + tok);
    }
  }

  private static boolean parseBoolProp(String value, String name) {
    if (!"true".equals(value) && !"false".equals(value)) {
      throw refuse("bad -Dghcjvm.rts." + name + " value " + value);
    }
    return "true".equals(value);
  }

  private static IllegalStateException refuse(String detail) {
    return new IllegalStateException("REFUSED: RtsFlags " + detail);
  }

  /** Test support: restores pinned defaults and disables the eventlog gate. */
  static void resetForTest() {
    generations = DEFAULT_GENERATIONS;
    flags = 0;
    capabilities = 0;
    stackSizeBytes = 0;
    maxHeapSizeBytes = 0;
    initialHeapSizeBytes = 0;
    idleGcBytes = 0;
    oldGenBytes = 0;
    statsFile = null;
    timingFile = null;
    debugFile = null;
    profOutput = null;
    heapProfFile = "";
    verbosity = 0;
    rtsoptsMode = RtsoptsMode.ALL;
    launchPropertiesApplied = false;
    envApplied = false;
    eventlogStyles = "";
    traceUser = false;
    StartupEvents.initEventLogging(false);
    ProfReportEmitter.apply(new ProfReportEmitter.RtsProfOptions(false, false, false, null));
  }
}
