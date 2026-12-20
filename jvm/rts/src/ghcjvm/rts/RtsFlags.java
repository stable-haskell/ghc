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
 * {@code -c[<threshold>]} compacting GC (pinned: bare {@code -c} sets
 * {@code compact}, a valued {@code -c<n>} sets only the threshold and
 * never sets or clears {@code compact}; acknowledged: HotSpot owns
 * collection and compact regions are simulated objects here, so the flag
 * is observably a no-op beyond {@link #compactGc()}); {@code -B} ring-bell
 * (pinned case {@code 'B'} sets {@code GcFlags.ringBell}; rung once per
 * real GC pass at pass start by {@code ThreadCensus.collectRuntime}
 * (pinned {@code stat_startGC}), repeated tokens accepted as in
 * {@code rtsflags002}); {@code -l<styles>} eventlog (enables the
 * {@link TraceSink} user-event gate, the native {@code -ls} lane);
 * {@code -A<size>} allocation area (acknowledged and dropped, same
 * HotSpot rationale as {@code -G}); {@code -N[<n>]} capabilities
 * (bare = host processors, {@code 0} refuses); {@code -K<size>} stack,
 * {@code -M<size>} max heap, {@code -H[<size>]} initial heap,
 * {@code -I[<secs>]}/{@code -Iw[<secs>]} idle GC (W299 pinned interval
 * forms; the legacy {@code -I<size>} spelling still records via
 * {@code decodeSize}) and {@code -O<size>} old-gen sizes decoded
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
 * <p>Note [W299 Pinned Flag Shapes]
 *
 * <p>The Pixel exit-2/exit-5 clusters traced here were valid pinned
 * shapes this parser refused as {@code unsupported} (Main lane exit 2,
 * JarMain lane exit 5): the stack-size family {@code -k[<kind>]<size>}
 * ({@code stack002} {@code +RTS -K32m -k4m -RTS}, {@code stack003}
 * {@code -kc1k -kb100}, {@code T5993} {@code -k8}), the stats kinds
 * {@code -T}/{@code -S[<file>]}, bare {@code -H}, pinned idle-GC
 * intervals {@code -I[<secs>]}/{@code -Iw[<secs>]}, nursery/large-alloc
 * sizes {@code -n<size>}/{@code -AL<size>}, {@code -Mgrace=<size>},
 * interval flags {@code -i/-C/-V[<secs>]}, factor flags
 * {@code -F/-Fd/-m}, {@code -maxN<n>}, {@code -g1}, the {@code -q*}
 * parallel-GC family, {@code -e<n>} sparks, {@code -R/-L} profiling
 * sizes, detailed profiling {@code -P/-Pa/-Pj/-pa/-pj}, {@code -w},
 * {@code -Z}, the {@code -x*} extended family ({@code -xn},
 * {@code -xq/-xr} sizes, {@code -xb} base-0 heap base, {@code -xm} hex), {@code -ol<file>}, and
 * the acknowledged long {@code --*} spellings (pinned
 * {@code RtsFlags.c} {@code case '-'} set). Sizes decode via pinned
 * {@link #decodeSize}; decimal sizes ({@code -xr0.125T}) via
 * {@link #parseDecimalSize}; intervals/factors via
 * {@link #parseInterval} (finite, non-negative; malformed refuses).
 * All are acknowledged-and-recorded (HotSpot owns physical memory and
 * scheduling here); none is silently dropped. {@code GHCRTS} values
 * carrying their own {@code +RTS}/{@code -RTS} brackets parse as-is
 * instead of being double-wrapped.
 *
 * <p>Pinned {@code -rtsopts=none/some} refusals are
 * {@code stg_exit(EXIT_FAILURE)} in {@code RtsFlags.c}
 * ({@code errorRtsOptsDisabled}); the launcher lanes map a plain
 * refusal here to exit 5 (JarMain) / exit 2 (Main usage), which is
 * exactly the {@code T12870b/c} {@code bad exit code (5)} cluster
 * (both tests expect exit 1). {@link #policyRefused} therefore exits
 * 1 with the refusal line when the caller is a launcher lane
 * ({@code Main}/{@code JarMain} on the startup stack), and keeps the
 * fail-closed exception for in-process/library callers.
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

  // W299 (See Note [W299 Pinned Flag Shapes]): decoded pinned shapes.
  // Sizes in bytes (0 = unset); intervals/factors as parsed doubles.
  private static volatile long stkChunkBytes;
  private static volatile long stkChunkBufferBytes;
  private static volatile long initialStkBytes;
  private static volatile long nurseryChunkBytes;
  private static volatile long allocAreaBytes;
  private static volatile long largeAllocBytes;
  private static volatile long maxHeapGraceBytes;
  private static volatile long allocLimitGraceBytes;
  private static volatile long addressSpaceBytes;
  private static volatile boolean heapSizeAuto;
  private static volatile boolean sweep;
  private static volatile boolean squeezeUpdFrames = true;
  private static volatile boolean nonmovingGc;
  private static volatile int gcStatsMode;
  /** Pinned {@code GcFlags.statsFile} non-NULL state: {@code openStatsFile}
   *  yields NULL for a bare or {@code stderr} suffix and a live pointer for
   *  any other file; {@code -T} never touches it (see Note [GCFlags
   *  pinned-unit getters]). */
  private static volatile boolean statsFilePresent;
  /** Pinned default {@code GcFlags.compactThreshold} (30.0); the {@code -c}
   * threshold was parsed and discarded before the GCFlags backing
   * (see Note [GCFlags pinned-unit getters]). */
  private static volatile double compactThreshold = 30.0;
  /** Pinned {@code GcFlags.heapBase} (default 0 = don't care), set by
   * {@code -xb<value>} (pinned {@code strToStgWord(..., 0)} base-0). */
  private static volatile long heapBase;
  /** Pinned {@code GcFlags.idleGCDelayTime} in nanoseconds (default
   * 300ms). Each non-{@code w} {@code -I} token updates it in argv
   * order; a zero value disables idle GC and leaves it unchanged. */
  private static volatile long idleGcDelayNs = 300_000_000L;
  private static volatile double idleWaitSecs = -1;
  private static volatile boolean idleGcDisabled;
  private static volatile double heapSampleSecs = -1;
  private static volatile double ctxtSwitchSecs = -1;
  private static volatile double tickSecs = -1;
  private static volatile double oldGenFactor = -1;
  private static volatile double returnDecayFactor = -1;
  private static volatile double pcFreeHeapPct = -1;
  private static volatile double retainerSecs = -1;
  private static volatile double ccsLengthSecs = -1;
  private static volatile int maxLocalSparks;
  private static volatile String eventlogFile;

  /**
   * W298: baked {@code -rtsopts} policy (pinned {@code RtsOpts}):
   * bare {@code -rtsopts} is {@code ALL}; the default (no baked policy)
   * is {@code ALL}, preserving the pre-policy lane behaviour.
   */
  enum RtsoptsMode { ALL, SOME, NONE, IGNORE, IGNORE_ALL }

  private static volatile RtsoptsMode rtsoptsMode = RtsoptsMode.ALL;

  /**
   * W94: a baked in-JAR policy (See Note [Baked RTS options marker] in
   * {@link JarMain}) locks the mode: later {@code -rtsopts} argv/GHCRTS
   * tokens outside brackets are ordinary program arguments. No runtime source can
   * bypass the compiled-in policy. Unlocked (no marker) the legacy
   * last-wins argv/launch-property assignment is unchanged.
   */
  private static volatile boolean bakedPolicyLocked;

  /** Whether a baked in-JAR policy currently locks {@link #rtsoptsMode()}. */
  static boolean bakedPolicyLocked() {
    return bakedPolicyLocked;
  }

  /** Lock in the baked marker policy (already validated by the reader). */
  static void lockBakedPolicy(RtsoptsMode mode) {
    rtsoptsMode = mode;
    bakedPolicyLocked = true;
  }

  /** Carry the exact value boundary determined by the flag parser.
   * The launcher can report the pinned startup error for any tier
   * without reparsing token prefixes or matching exception text. */
  static final class BadSize extends IllegalStateException {
    private static final long serialVersionUID = 1L;
    final String diagnostic;

    BadSize(String tok, String value) {
      super("REFUSED: RtsFlags bad size in " + tok);
      diagnostic = pinnedSizeDiagnostic(tok, value);
    }

    BadSize(String tok) {
      super("REFUSED: RtsFlags bad size in " + tok);
      diagnostic = allocRangeDiagnostic(tok);
    }

    /** Range refusal with the caller's enforced bounds (pinned
     *  {@code decodeSize} {@code size outside allowed range} line). */
    BadSize(String tok, long min, long max) {
      super("REFUSED: RtsFlags bad size in " + tok);
      diagnostic = "error in RTS option " + tok
          + ": size outside allowed range (" + min + " - " + max + ")";
    }
  }

  /*
   * Note [W430 Bad interval values]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Pinned case 'i'/'C'/'V' runs parseDouble on the attached value;
   * failure is errorBelch("bad value for -i") (resp. -C/-V) plus
   * errorUsage, i.e. EXIT_FAILURE (T17720a/b/c expect exit 1).
   * BadInterval carries that exact diagnostic so JarMain can print
   * "<prog>: bad value for -X" and exit 1, mirroring BadSize. Bare
   * -i/-C/-V carry no value and stay valid pinned shapes.
   *
   * Use the C decimal and hex grammar here and in the testsuite wrapper.
   * Java accepts type suffixes and requires binary exponents for hex.
   * Retain the finite, nonnegative RTS contract and diagnose underflow
   * of a nonzero significand instead of silently disabling the timer.
   */
  static final class BadInterval extends IllegalStateException {
    private static final long serialVersionUID = 1L;
    final String diagnostic;

    BadInterval(String flag, String tok) {
      super("REFUSED: RtsFlags bad interval in " + tok);
      diagnostic = "bad value for " + flag;
    }
  }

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

  /** Current {@code -G<n>} generations value (pinned default {@link #DEFAULT_GENERATIONS}).
   * Public: generated {@code hs.main.Main} classes outside this package
   * invoke the symbolic GCFlags getters by exact name/descriptor (see
   * Note [GCFlags pinned-unit getters for GHC.RTS.Flags]). */
  public static int generations() {
    return generations;
  }

  /** Whether {@code -c} (compacting GC) was requested; execution is HotSpot-owned. */
  public static boolean compactGc() {
    return (flags & FLAG_COMPACT_GC) != 0;
  }

  /**
   * Whether {@code -B} was requested. At each real GC start the bell is
   * rung once via {@code ErrorBelchOps.debugBelch2} (pinned
   * {@code stat_startGC}); see {@code ThreadCensus.collectRuntime}.
   */
  public static boolean ringBell() {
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

  // W299 getters (See Note [W299 Pinned Flag Shapes]).
  static long stkChunkBytes() { return stkChunkBytes; }
  static long stkChunkBufferBytes() { return stkChunkBufferBytes; }
  static long initialStkBytes() { return initialStkBytes; }
  static long nurseryChunkBytes() { return nurseryChunkBytes; }
  static long allocAreaBytes() { return allocAreaBytes; }
  static long largeAllocBytes() { return largeAllocBytes; }
  static long maxHeapGraceBytes() { return maxHeapGraceBytes; }
  static long addressSpaceBytes() { return addressSpaceBytes; }
  static boolean heapSizeAuto() { return heapSizeAuto; }
  public static boolean sweep() { return sweep; }
  public static boolean squeezeUpdFrames() { return squeezeUpdFrames; }
  static boolean nonmovingGc() { return nonmovingGc; }
  static boolean idleGcDisabled() { return idleGcDisabled; }
  static int gcStatsMode() { return gcStatsMode; }
  static double ctxtSwitchSecs() { return ctxtSwitchSecs; }
  static double heapSampleSecs() { return heapSampleSecs; }
  static int maxLocalSparks() { return maxLocalSparks; }
  static String eventlogFile() { return eventlogFile; }

  /*
   * Note [GCFlags pinned-unit getters for GHC.RTS.Flags]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The pinned {@code GHC.Internal.RTS.Flags.getGCFlags} peeks the C
   * {@code GC_FLAGS} struct field by field: byte sizes are stored by
   * this parser in bytes, but the struct (and therefore the Haskell
   * record) holds stack sizes in words (8 bytes) and heap sizes in
   * blocks (4096 bytes, pinned {@code BLOCK_SHIFT 12}). Unset here is
   * the 0 / -1 sentinel the byte getters expose; where the pinned
   * {@code initRtsFlagsDefaults} default is a constant, the getter
   * substitutes it exactly. One field has no pinned constant
   * default reachable here: {@code maxStkSize} (pinned default is
   * 80% of physical memory -- a host value this target deliberately
   * does not fabricate; the JVM explicit stack is unbounded, so
   * unset reports 0, the pinned "no stack limit" spelling that
   * {@code stack004} sets explicitly with {@code -K0}).
   * {@code heapBase} is recorded from pinned {@code -xb<value>}
   * (base-0 {@code strToStgWord}) and reported as the plain pinned
   * {@code Word} value, never as an escaping address; only
   * {@code numa}/{@code numaMask} (pinned defaults false/1) stay
   * constant, because their tokens ({@code --numa[=]},
   * {@code --debug-numa}) refuse in this parser, so the constants
   * are exact for every run that reaches Haskell code.
   * {@code giveStats} remaps this parser's mode numbering
   * (-T=1, -S=2, -s=3, -t=4) onto the pinned enum (none 0, collect 1,
   * oneline 2, summary 3, verbose 4). The pinned {@code statsFile}
   * pointer is independent state: cases {@code 'S'}/{@code 's'}/
   * {@code 't'} all reach {@code openStatsFile(suffix, NULL, ...)}
   * (pinned {@code -t} also opens the stats file; the timing-file
   * string recorded here is the legacy lane spelling), which yields
   * NULL for a bare or {@code "stderr"} suffix and a live pointer for
   * any other file, while case {@code 'T'} sets {@code giveStats}
   * only and leaves the pointer untouched. The returned address is
   * only ever null-tested by {@code peekFilePath}, which discards it.
   * The heap/idle getters additionally apply pinned
   * {@code normaliseRtsOpts} (post-parse, in pinned order): a zero
   * tick interval (bare {@code -V}/{@code -V0}) zeroes
   * {@code idleGCDelayTime}; a nonzero {@code maxHeapSize} smaller
   * than {@code heapSizeSuggestion} is bumped to the suggestion;
   * {@code minAllocAreaSize} larger than the (bumped) maximum heap
   * is clamped to it; and a clamped {@code minAllocAreaSize} of at
   * least 16MiB forces {@code nurseryChunkSize} to 1024 blocks,
   * overriding any {@code -n}. The raw byte getters stay
   * unnormalised (the older profile).
   * {@code idleGCDelayTime} is Time (nanoseconds): each {@code -I}
   * token applies in argv order with pinned {@code atof} semantics
   * (a legacy suffixed spelling such as {@code -I1k} reads 1.0s; its
   * decoded size is still recorded in {@link #idleGcBytes()}), a
   * zero value sets {@code doIdleGC=false} and leaves the delay
   * unchanged, and bare {@code -I}/{@code -Iw} change neither.
   * Unset keeps the pinned 300ms default. No getter here reads a
   * host statistic.
   *
   * <p>Visibility: exactly these symbolic getters (plus
   * {@link #generations()}, {@link #compactGc()}, {@link #ringBell()},
   * {@link #sweep()} and {@link #squeezeUpdFrames()}) are {@code public},
   * because generated {@code hs.main.Main} classes outside
   * {@code ghcjvm.rts} invoke them by exact name/descriptor. Every
   * other getter in this class stays package-private.
   */
  private static long words32(long bytes) { return (bytes / 8) & 0xffffffffL; }
  private static long blocks32(long bytes) { return (bytes / 4096) & 0xffffffffL; }

  public static long gcGiveStats() {
    return switch (gcStatsMode) {
      case 1 -> 1L;   // -T collect
      case 2 -> 4L;   // -S verbose
      case 3 -> 3L;   // -s summary
      case 4 -> 2L;   // -t oneline
      default -> 0L;
    };
  }

  public static Addr gcStatsFileAddr() {
    return statsFilePresent ? Addr.pure(8) : Addr.nullAddr();
  }

  // Pinned normaliseRtsOpts derivation, in pinned order (see Note
  // [GCFlags pinned-unit getters]): bump maxHeap to the suggestion,
  // then clamp minAlloc to the bumped maximum. Computed here rather
  // than stored, so later tokens and partial parses cannot desync it.
  private static long effectiveMaxHeapBlocks() {
    long maxHeap = blocks32(maxHeapSizeBytes);
    long suggestion = blocks32(initialHeapSizeBytes);
    return maxHeap != 0 && suggestion > maxHeap ? suggestion : maxHeap;
  }

  private static long effectiveMinAllocBlocks() {
    long minAlloc = allocAreaBytes == 0 ? 1024L : blocks32(allocAreaBytes);
    long maxHeap = effectiveMaxHeapBlocks();
    return maxHeap != 0 && minAlloc > maxHeap ? maxHeap : minAlloc;
  }

  /** {@code -K}: pinned caps the byte size at UINT32_MAX before /8. */
  public static long gcMaxStkSizeWords() {
    return Math.min(stackSizeBytes, 0xffffffffL) / 8;
  }

  public static long gcInitialStkSizeWords() {
    return initialStkBytes == 0 ? 128L : words32(initialStkBytes);
  }

  public static long gcStkChunkSizeWords() {
    return stkChunkBytes == 0 ? 4096L : words32(stkChunkBytes);
  }

  public static long gcStkChunkBufferSizeWords() {
    return stkChunkBufferBytes == 0 ? 128L : words32(stkChunkBufferBytes);
  }

  public static long gcMaxHeapSizeBlocks() { return effectiveMaxHeapBlocks(); }

  public static long gcMinAllocAreaBlocks() { return effectiveMinAllocBlocks(); }

  public static long gcLargeAllocLimBlocks() { return blocks32(largeAllocBytes); }

  public static long gcNurseryChunkBlocks() {
    // Pinned: minAllocAreaSize >= 16MiB (4096 blocks, after the -M
    // clamp above) forces nurseryChunkSize to 4MiB (1024 blocks).
    return effectiveMinAllocBlocks() >= 4096L ? 1024L : blocks32(nurseryChunkBytes);
  }

  public static long gcMinOldGenBlocks() {
    return oldGenBytes == 0 ? 256L : blocks32(oldGenBytes);
  }

  public static long gcHeapSizeSuggestionBlocks() {
    return blocks32(initialHeapSizeBytes);
  }

  public static boolean gcHeapSizeSuggestionAuto() { return heapSizeAuto; }

  public static double gcOldGenFactor() { return oldGenFactor < 0 ? 2.0 : oldGenFactor; }

  public static double gcReturnDecayFactor() {
    return returnDecayFactor < 0 ? 4.0 : returnDecayFactor;
  }

  public static double gcPcFreeHeap() { return pcFreeHeapPct < 0 ? 3.0 : pcFreeHeapPct; }

  public static double gcCompactThreshold() { return compactThreshold; }

  public static boolean gcDoIdleGc() { return !idleGcDisabled; }

  public static long gcIdleGCDelayTime() {
    // Pinned normaliseRtsOpts: a zero master tick interval (bare -V
    // or -V0, in any argv position) zeroes idleGCDelayTime.
    return tickSecs == 0.0 ? 0L : idleGcDelayNs;
  }

  public static long gcHeapBase() { return heapBase; }

  public static long gcAllocLimitGraceBlocks() {
    return allocLimitGraceBytes == 0 ? 25L : allocLimitGraceBytes / 4096;
  }

  public static boolean gcNuma() { return false; }

  public static long gcNumaMask() { return 1L; }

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
    if (bakedPolicyLocked) {
      return parseLinkedArgs(args);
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
          throw policyRefused("--rts-flag not allowed under -rtsopts=" + rtsoptsPolicy());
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
          throw policyRefused("+RTS not allowed under -rtsopts=" + rtsoptsPolicy());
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

  /*
   * Note [Linked program argument splitting]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * setupRtsFlags in pinned rts/RtsFlags.c first partitions argv, then
   * calls procRtsOpts on the collected words. Empty brackets do not
   * require permission. Neither -rtsopts nor --rts-flag is a switch of
   * a linked program. Those belong to the legacy launcher alone.
   * ignore skips argv splitting but still consumes GHCRTS. ignoreAll
   * suppresses both tiers. Neither suppresses the baked defaults.
   */
  private static List<String> parseLinkedArgs(List<String> args) {
    List<String> program = new ArrayList<>();
    List<String> options = new ArrayList<>();
    boolean done = rtsoptsMode == RtsoptsMode.IGNORE || rtsoptsMode == RtsoptsMode.IGNORE_ALL;
    boolean inRts = false;
    for (String arg : args) {
      if (arg == null) {
        throw refuse("null program argument");
      }
      if (done) {
        program.add(arg);
      } else if (arg.equals("--RTS") || arg.equals("--")) {
        done = true;
        if (arg.equals("--")) {
          program.add(arg);
        }
      } else if (arg.equals("+RTS") || arg.equals("-RTS")) {
        inRts = arg.equals("+RTS");
      } else {
        (inRts ? options : program).add(arg);
      }
    }
    applyLinkedOptions(options);
    return program;
  }

  static final class Disabled extends IllegalStateException {
    private static final long serialVersionUID = 1L;
    final String diagnostic;

    Disabled(String reason) {
      super("REFUSED: RtsFlags " + reason);
      diagnostic = reason + " Link with -rtsopts to enable them.";
    }
  }

  private static void applyLinkedOptions(List<String> options) {
    if (options.isEmpty()) {
      return;
    }
    if (rtsoptsMode == RtsoptsMode.NONE) {
      throw new Disabled("RTS options are disabled.");
    }
    if (rtsoptsMode == RtsoptsMode.SOME) {
      // A conservative subset of OPTION_SAFE. In particular output
      // filenames on the statistics flags require full permission.
      for (String option : options) {
        switch (option) {
          case "-T", "-S", "-s", "-t", "-N" -> { }
          default -> {
            if (!option.startsWith("-N")) {
              throw new Disabled("Most RTS options are disabled.");
            }
            if (parseCapabilities(option.substring(2), option)
                > Runtime.getRuntime().availableProcessors()) {
              throw new Disabled("Using large values for -N is not allowed by default.");
            }
          }
        }
      }
    }
    applyBakedPayload(options);
  }

  /**
   * Applies the whitespace-split {@code GHCRTS} environment value (bracket
   * markers are not expected there; a {@code +RTS}/{@code -RTS} token is
   * consumed as a mode toggle by {@link #parse} semantics on the split
   * list). Empty or absent env applies nothing. Call before {@link #parse}
   * so command-line flags override the environment, as pinned.
   */
  static void applyEnv() {
    applyEnvForProgram("ghc-jvm");
  }

  static void applyEnvForProgram(String program) {
    if (envApplied) {
      return;
    }
    // Only the legacy launcher suppresses GHCRTS in both ignore modes.
    if (rtsoptsMode != RtsoptsMode.IGNORE_ALL
        && (bakedPolicyLocked || rtsoptsMode != RtsoptsMode.IGNORE)) {
      applyEnvironment(System.getenv("GHCRTS"), program);
    }
    envApplied = true;
  }

  /** Test seam for {@link #applyEnv()}: applies one raw env value. */
  static void applyEnv(String ghcrts) {
    applyEnvironment(ghcrts, "ghc-jvm");
  }

  private static void applyEnvironment(String ghcrts, String program) {
    if (bakedPolicyLocked) {
      if (ghcrts == null || rtsoptsMode == RtsoptsMode.IGNORE_ALL) {
        return;
      }
      if (rtsoptsMode == RtsoptsMode.NONE) {
        System.err.println(program
            + ": Warning: Ignoring GHCRTS variable as RTS options are disabled.\n"
            + "         Link with -rtsopts to enable them.");
      } else if (!ghcrts.isBlank()) {
        applyLinkedOptions(List.of(ghcrts.trim().split("\\s+")));
      }
      return;
    }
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
    // route through a synthetic bracket to apply them as RTS flags. A
    // value carrying its own brackets parses as-is (W299).
    boolean bracketed = toks.contains("+RTS") || toks.contains("-RTS")
        || toks.contains("--RTS") || toks.contains("--");
    List<String> rest = new ArrayList<>();
    if (!bracketed) {
      rest.add("+RTS");
    }
    rest.addAll(toks);
    if (!bracketed) {
      rest.add("-RTS");
    }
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

  /** Pinned setupRtsFlags applies defaults with RtsOptsAll, regardless
   * of the policy controlling GHCRTS and subsequent command-line flags. */
  static void applyBakedPayload(List<String> tokens) {
    for (int i = 0; i < tokens.size(); i++) {
      String tok = tokens.get(i);
      if (tok.equals("-po")) {
        if (++i >= tokens.size() || tokens.get(i).isEmpty()) {
          throw refuse("-po needs a non-empty file");
        }
        profOutput = tokens.get(i);
      } else {
        applyFlag(tok);
      }
    }
  }

  /** End of the decimal prefix accepted by the pinned size parser. */
  private static int numberEnd(String s) {
    int i = 0;
    int len = s.length();
    if (i < len && (s.charAt(i) == '+' || s.charAt(i) == '-')) {
      i++;
    }
    int digits = 0;
    while (i < len && s.charAt(i) >= '0' && s.charAt(i) <= '9') {
      i++;
      digits++;
    }
    if (i < len && s.charAt(i) == '.') {
      int j = i + 1;
      int frac = 0;
      while (j < len && s.charAt(j) >= '0' && s.charAt(j) <= '9') {
        j++;
        frac++;
      }
      if (digits > 0 || frac > 0) {
        i = j;
        digits += frac;
      }
    }
    if (digits == 0) {
      return 0;
    }
    if (i < len && (s.charAt(i) == 'e' || s.charAt(i) == 'E')) {
      int j = i + 1;
      if (j < len && (s.charAt(j) == '+' || s.charAt(j) == '-')) {
        j++;
      }
      int expDigits = 0;
      while (j < len && s.charAt(j) >= '0' && s.charAt(j) <= '9') {
        j++;
        expDigits++;
      }
      if (expDigits > 0) {
        i = j;
      }
    }
    return i;
  }

  private static long sizeUnit(char suffix) {
    return switch (suffix) {
      case 't', 'T' -> 1L << 40;
      case 'g', 'G' -> 1L << 30;
      case 'm', 'M' -> 1L << 20;
      case 'k', 'K' -> 1024L;
      case 'w', 'W' -> 8L;
      case 'b', 'B' -> 1L;
      default -> 0L;
    };
  }

  private static String pinnedSizeDiagnostic(String tok, String s) {
    int end = numberEnd(s);
    if (!s.isEmpty() && end == 0) {
      return "error in RTS option " + tok + ": unable to parse number '" + s + "'";
    }
    if (end < s.length() && sizeUnit(s.charAt(end)) == 0) {
      return "error in RTS option " + tok + ": unknown unit suffix '" + s.charAt(end) + "'";
    }
    return null;
  }

  // Pinned -A/-AL bounds: decodeSize(flag, offset, 2*BLOCK_SIZE,
  // HS_INT_MAX) with BLOCK_SIZE = 1 << 12 and HS_INT_MAX = INT64_MAX
  // on this 64-bit model. The diagnostic prints the unsigned word
  // spellings of those bounds, so the maximum is Long.MAX_VALUE.
  private static final long ALLOC_SIZE_MIN = 8192L;

  private static String allocRangeDiagnostic(String tok) {
    return "error in RTS option " + tok + ": size outside allowed range ("
        + ALLOC_SIZE_MIN + " - " + Long.MAX_VALUE + ")";
  }

  /*
   * Note [Linked allocation size rounding]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The pinned decodeSize uses strtod, scales by the unit and only
   * then truncates to an integer. Even the decimal text of Long.MAX_VALUE
   * rounds to 2^63. Check this exclusive boundary before Java can
   * saturate the conversion. Keep the checked grammar to one suffix.
   */
  private static long decodePinnedAllocSize(String s, String tok) {
    if (s.isEmpty()) {
      throw new BadSize(tok);
    }
    int end = numberEnd(s);
    long unit = end == s.length() ? 1L : sizeUnit(s.charAt(end));
    if (end == 0 || unit == 0 || end + 1 < s.length()) {
      throw new BadSize(tok, s);
    }
    double bytes = Double.parseDouble(s.substring(0, end)) * unit;
    if (!(bytes >= ALLOC_SIZE_MIN && bytes < 0x1p63)) {
      throw new BadSize(tok);
    }
    return (long) bytes;
  }

  /** Pinned {@code openStatsFile(suffix, NULL, ...)} pointer outcome:
   *  NULL (= stderr) for a bare or exactly {@code "stderr"} suffix, a
   *  live pointer for any other file name. */
  private static boolean statsFilePresentFor(String suffix) {
    return !(suffix.isEmpty() || suffix.equals("stderr"));
  }

  /** Applies one in-bracket RTS token; unknown shapes refuse. */
  private static void applyFlag(String tok) {
    if (tok.startsWith("-G")) {
      generations = parseGenerations(tok.substring(2), tok);
    } else if (tok.startsWith("-B")) {
      // Pinned RtsFlags.c case 'B' advances one byte then checks
      // for the end of the token. Repetitions must be separate flags.
      if (!tok.equals("-B")) {
        throw refuse("bad ring-bell flag " + tok);
      }
      setFlag(FLAG_RING_BELL, true);
    } else if (tok.startsWith("-c")) {
      String rest = tok.substring(2);
      if (rest.isEmpty()) {
        // Pinned case 'c': only bare -c sets GcFlags.compact.
        setFlag(FLAG_COMPACT_GC, true);
      } else {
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
        // Pinned: a valued -c<n> sets only compactThreshold; it
        // neither sets nor clears compact, in either token order.
        compactThreshold = threshold;
      }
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
    } else if (tok.startsWith("-AL") && (bakedPolicyLocked || tok.length() > 2)) {
      // W299: large-object allocation limit (pinned -AL<size>). The
      // locked linked tier uses pinned strtod decodeSize (M3); the
      // unmarked legacy lane keeps digit-only decodeSize.
      largeAllocBytes = bakedPolicyLocked
          ? decodePinnedAllocSize(tok.substring(3), tok)
          : decodeSize(tok.substring(3), tok);
    } else if (tok.startsWith("-A") && (bakedPolicyLocked || tok.length() > 2)) {
      // Allocation-area GC hint: acknowledged, HotSpot owns collection.
      allocAreaBytes = bakedPolicyLocked
          ? decodePinnedAllocSize(tok.substring(2), tok)
          : decodeSize(tok.substring(2), tok);
    } else if (tok.equals("-N")) {
      capabilities = Runtime.getRuntime().availableProcessors();
    } else if (tok.startsWith("-N")) {
      capabilities = parseCapabilities(tok.substring(2), tok);
    } else if (tok.startsWith("-K") && tok.length() > 2) {
      stackSizeBytes = decodeSize(tok.substring(2), tok);
    } else if (tok.startsWith("-M") && tok.length() > 2) {
      String rest = tok.substring(2);
      if (rest.startsWith("grace=")) {
        // W299: pinned -Mgrace=<size> (heap-limit grace, acknowledged).
        maxHeapGraceBytes = decodeSize(rest.substring(6), tok);
      } else {
        maxHeapSizeBytes = decodeSize(rest, tok);
      }
    } else if (tok.equals("-H")) {
      // W299: pinned bare -H selects the automatic heap-size suggestion.
      heapSizeAuto = true;
    } else if (tok.startsWith("-H") && tok.length() > 2) {
      initialHeapSizeBytes = decodeSize(tok.substring(2), tok);
    } else if (tok.startsWith("-I")) {
      applyIdleGc(tok);
    } else if (tok.startsWith("-O") && tok.length() > 2) {
      oldGenBytes = decodeSize(tok.substring(2), tok);
    } else if (tok.startsWith("-k")) {
      // W299: pinned stack-size family -k/-ki/-kc/-kb<size> (acknowledged:
      // the -Dghcjvm.rts.stackLimit lane owns slot limits).
      applyStkSize(tok);
    } else if (tok.startsWith("-n") && tok.length() > 2) {
      // W299: pinned nursery chunk size -n<size> (acknowledged).
      nurseryChunkBytes = decodeSize(tok.substring(2), tok);
    } else if (tok.equals("-T")) {
      // W299: pinned -T collects GC statistics; case 'T' never opens
      // or clears the stats file, so a prior -s<file> pointer survives.
      gcStatsMode = 1;
    } else if (tok.startsWith("-S")) {
      // W299: pinned -S[<file>] verbose GC statistics (openStatsFile).
      gcStatsMode = 2;
      statsFile = tok.substring(2);
      statsFilePresent = statsFilePresentFor(statsFile);
    } else if (tok.startsWith("-s")) {
      gcStatsMode = 3;
      statsFile = tok.substring(2);
      statsFilePresent = statsFilePresentFor(statsFile);
    } else if (tok.startsWith("-t")) {
      gcStatsMode = 4;
      timingFile = tok.substring(2);
      // Pinned case 't' also reaches openStatsFile for statsFile.
      statsFilePresent = statsFilePresentFor(timingFile);
    } else if (tok.startsWith("-D")) {
      debugFile = tok.substring(2);
    } else if (tok.startsWith("-v") && tok.length() > 2) {
      verbosity = parseNonNegative(tok.substring(2), tok);
    } else if (tok.equals("-p") || tok.equals("-prof") || tok.equals("-xc")
        || tok.startsWith("-fprof-auto") || (tok.startsWith("-po") && tok.length() > 3)) {
      applyProfToken(tok);
    } else if (isHeapProfToken(tok)) {
      applyHeapProfToken(tok);
    } else if (tok.equals("-P") || tok.equals("-Pa") || tok.equals("-Pj")
        || tok.equals("-pa") || tok.equals("-pj")) {
      // W299: pinned detailed/all/JSON cost-centre profiling shapes.
      setFlag(FLAG_PROFILING, true);
      ProfReportEmitter.apply(new ProfReportEmitter.RtsProfOptions(
          true, exceptionTrace(), fprofAuto(), profOutput));
    } else if (tok.equals("-w")) {
      // W299: pinned -w (eager GC sweep; acknowledged).
      sweep = true;
    } else if (tok.equals("-Z")) {
      // W299: pinned -Z disables update-frame squeezing (acknowledged).
      squeezeUpdFrames = false;
    } else if (tok.startsWith("-F") && tok.length() > 2) {
      // W299: pinned -F<factor> / -Fd<factor> GC factors (acknowledged).
      if (tok.charAt(2) == 'd') {
        returnDecayFactor = parseInterval(tok.substring(3), tok);
      } else {
        oldGenFactor = parseInterval(tok.substring(2), tok);
      }
    } else if (tok.startsWith("-maxN") && tok.length() > 5) {
      // W299: pinned -maxN<n> capability cap (clamped as pinned).
      int n = parseCapabilities(tok.substring(5), tok);
      capabilities = Math.min(n, Runtime.getRuntime().availableProcessors());
    } else if (tok.startsWith("-m") && tok.length() > 2) {
      // W299: pinned -m<pct> free-heap percentage, 0..100 (acknowledged).
      double pct = parseInterval(tok.substring(2), tok);
      if (pct > 100.0) {
        throw refuse("bad free-heap percentage in " + tok);
      }
      pcFreeHeapPct = pct;
    } else if (tok.equals("-g1")) {
      // W299: pinned -g1 backwards-compat parallel-GC disable (acknowledged).
    } else if (tok.startsWith("-q")) {
      applyParGc(tok);
    } else if (tok.startsWith("-e")) {
      // W299: pinned -e[<n>] max local sparks (bare = unchanged).
      if (tok.length() > 2) {
        maxLocalSparks = parseCapabilities(tok.substring(2), tok);
      }
    } else if (tok.startsWith("-C")) {
      // W299: pinned -C[<secs>] context-switch interval (acknowledged).
      // W430 (See Note [W430 Bad interval values]): bad attached
      // values refuse with the pinned "bad value for -C" diagnostic.
      ctxtSwitchSecs = tok.length() == 2 ? 0.0
          : parsePinnedInterval(tok.substring(2), tok, "-C");
    } else if (tok.startsWith("-V")) {
      // W299: pinned -V[<secs>] master tick interval (acknowledged).
      tickSecs = tok.length() == 2 ? 0.0
          : parsePinnedInterval(tok.substring(2), tok, "-V");
    } else if (tok.startsWith("-i")) {
      // W299: pinned -i[<secs>] heap-sample interval (acknowledged).
      if (tok.length() > 2) {
        heapSampleSecs = parsePinnedInterval(tok.substring(2), tok, "-i");
      }
    } else if (tok.startsWith("-R") && tok.length() > 2) {
      // W299: pinned -R<secs> max retainer-set size (acknowledged).
      retainerSecs = parseInterval(tok.substring(2), tok);
    } else if (tok.startsWith("-L") && tok.length() > 2) {
      // W299: pinned -L<secs> CCS length, must be positive (acknowledged).
      double secs = parseInterval(tok.substring(2), tok);
      if (secs <= 0.0) {
        throw refuse("bad CCS length in " + tok);
      }
      ccsLengthSecs = secs;
    } else if (tok.startsWith("-o")) {
      // W299: pinned -ol<file> eventlog output (acknowledged).
      if (!tok.startsWith("-ol") || tok.length() <= 3) {
        throw refuse("bad output flag " + tok);
      }
      eventlogFile = tok.substring(3);
    } else if (tok.startsWith("-x")) {
      applyExtended(tok);
    } else if (tok.startsWith("--")) {
      applyLongFlag(tok);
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

  /** W299: pinned idle-GC shapes {@code -I[<secs>]}, {@code -Iw[<secs>]}. */
  private static void applyIdleGc(String tok) {
    String rest = tok.substring(2);
    if (rest.isEmpty()) {
      return;
    }
    if (rest.charAt(0) == 'w') {
      if (rest.length() > 1) {
        idleWaitSecs = parseInterval(rest.substring(1), tok);
      }
      return;
    }
    double secs;
    try {
      secs = parseInterval(rest, tok);
    } catch (IllegalStateException notAPlainInterval) {
      // Legacy acknowledged lane: -I<size> recorded via decodeSize
      // (preserved in idleGcBytes), but pinned atof reads only the
      // leading number as seconds (-I1k is 1.0s, not 1024ns).
      long legacyBytes = decodeSize(rest, tok);
      secs = leadingAtofSeconds(rest, tok);
      idleGcBytes = legacyBytes;
    }
    // Pinned case 'I': t == 0 only clears doIdleGC and leaves
    // idleGCDelayTime unchanged; t > 0 re-enables and replaces it.
    // Tokens apply in argv order, so the last non-zero -I wins.
    if (secs == 0.0) {
      idleGcDisabled = true;
    } else {
      idleGcDisabled = false;
      idleGcDelayNs = (long) (secs * 1_000_000_000.0);
    }
  }

  /*
   * Note [Explicit initial stack size range]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Pinned case 'k' decodes -k/-ki via decodeSize(flag, offset,
   * sizeof(W_), HS_WORD_MAX): an explicit size below one word (8
   * bytes, including a bare -k/-ki whose decodeSize value is 0)
   * refuses with the pinned outside-range diagnostic. This JVM
   * additionally caps the explicit request at 16 MiB, bounding the
   * per-fiber eager dual-array allocation that consumes
   * initialStkBytes(). The guard fires before assignment, so a
   * refusal leaves the prior value (0 = absent) untouched. -K, -kc
   * and -kb are not guarded here and keep their prior behaviour.
   */
  private static final long INITIAL_STK_MIN_BYTES = 8L;
  private static final long INITIAL_STK_MAX_BYTES = 16_777_216L;

  private static long decodeInitialStkSize(String s, String tok) {
    if (s.isEmpty()) {
      throw new BadSize(tok, INITIAL_STK_MIN_BYTES, INITIAL_STK_MAX_BYTES);
    }
    long size = decodeSize(s, tok);
    if (size < INITIAL_STK_MIN_BYTES || size > INITIAL_STK_MAX_BYTES) {
      throw new BadSize(tok, INITIAL_STK_MIN_BYTES, INITIAL_STK_MAX_BYTES);
    }
    return size;
  }

  /** W299: pinned stack-size family {@code -k/-ki/-kc/-kb<size>}. */
  private static void applyStkSize(String tok) {
    String rest = tok.substring(2);
    if (!rest.isEmpty() && (rest.charAt(0) == 'c' || rest.charAt(0) == 'b'
        || rest.charAt(0) == 'i')) {
      if (rest.charAt(0) == 'c') {
        stkChunkBytes = decodeSize(rest.substring(1), tok);
      } else if (rest.charAt(0) == 'b') {
        stkChunkBufferBytes = decodeSize(rest.substring(1), tok);
      } else {
        initialStkBytes = decodeInitialStkSize(rest.substring(1), tok);
      }
    } else {
      initialStkBytes = decodeInitialStkSize(rest, tok);
    }
  }

  /** W299: pinned parallel-GC family {@code -qg/-qb/-qi/-qn/-qa/-qm/-qw}. */
  private static void applyParGc(String tok) {
    if (tok.length() < 3) {
      throw refuse("incomplete RTS option " + tok);
    }
    String tail = tok.substring(3);
    switch (tok.charAt(2)) {
      case 'g', 'b', 'i' -> {
        if (!tail.isEmpty()) {
          parseNonNegative(tail, tok);
        }
      }
      case 'n' -> parseCapabilities(tail, tok);
      case 'a', 'm', 'w' -> { }
      default -> throw refuse("unknown RTS option " + tok);
    }
  }

  /** W299: pinned extended family {@code -xn/-xq/-xr/-xb/-xm} ({@code -xc} rides the prof lane). */
  private static void applyExtended(String tok) {
    if (tok.equals("-xn")) {
      nonmovingGc = true;
    } else if (tok.startsWith("-xq") && tok.length() > 3) {
      allocLimitGraceBytes = parseDecimalSize(tok.substring(3), tok);
    } else if (tok.startsWith("-xr") && tok.length() > 3) {
      addressSpaceBytes = parseDecimalSize(tok.substring(3), tok);
    } else if (tok.startsWith("-xb") && tok.length() > 3) {
      heapBase = parseHeapBase(tok.substring(3), tok);
    } else if (tok.startsWith("-xm")) {
      String rest = tok.substring(3);
      if (!rest.isEmpty() && parseHex(rest, tok) > 0x80000000L) {
        throw refuse("bad linkerMemBase in " + tok);
      }
    } else {
      throw refuse("unknown RTS option " + tok);
    }
  }

  /** W299: acknowledged pinned long spellings (pinned {@code case '-'} set). */
  private static void applyLongFlag(String tok) {
    switch (tok) {
      case "--machine-readable", "--nonmoving-gc", "--copying-gc",
          "--disable-delayed-os-memory-return", "--optimistic-linking",
          "--null-eventlog-writer", "--generate-stack-traces=yes",
          "--generate-stack-traces=no", "--install-signal-handlers=yes",
          "--install-signal-handlers=no", "--install-seh-handlers=yes",
          "--install-seh-handlers=no", "--generate-crash-dumps",
          "--internal-counters", "--read-tix-file=yes", "--read-tix-file=no",
          "--write-tix-file=yes", "--write-tix-file=no",
          "--no-automatic-heap-samples", "--no-automatic-time-samples",
          "--automatic-era-increment", "--long-gc-sync" -> {
        if (tok.equals("--nonmoving-gc")) {
          nonmovingGc = true;
        }
        if (tok.equals("--copying-gc")) {
          nonmovingGc = false;
        }
      }
      default -> {
        if (tok.startsWith("--eventlog-flush-interval=")) {
          parseInterval(tok.substring("--eventlog-flush-interval=".length()), tok);
        } else if (tok.startsWith("--long-gc-sync=")) {
          parseInterval(tok.substring("--long-gc-sync=".length()), tok);
        } else if (tok.startsWith("--nonmoving-dense-allocator-count=")) {
          int n = parseNonNegative(
              tok.substring("--nonmoving-dense-allocator-count=".length()), tok);
          if (n < 1 || n > 65535) {
            throw refuse("bad dense-allocator count in " + tok);
          }
        } else if (tok.startsWith("--io-manager=")) {
          String mgr = tok.substring("--io-manager=".length());
          if (!mgr.equals("auto") && !mgr.equals("native")) {
            throw refuse("bad io-manager choice in " + tok);
          }
        } else {
          throw refuse("unsupported RTS flag " + tok);
        }
      }
    }
  }

  // See Note [W430 Bad interval values]. Possessive digit runs are
  // disjoint from the decimal point and exponent. The two capturing
  // groups exclude the sign, prefix and exponent from the zero test.
  private static final java.util.regex.Pattern INTERVAL = java.util.regex.Pattern.compile(
      "\\s*+[+-]?(?:0[xX]((?:\\p{XDigit}++(?:\\.\\p{XDigit}*+)?|\\.\\p{XDigit}++))"
      + "(?:[pP][+-]?[0-9]++)?|([0-9]++(?:\\.[0-9]*+)?|\\.[0-9]++)"
      + "(?:[eE][+-]?[0-9]++)?)\\s*+");

  private static double parsePinnedInterval(String digits, String tok, String flag) {
    java.util.regex.Matcher match = INTERVAL.matcher(digits);
    if (!match.matches()) {
      throw new BadInterval(flag, tok);
    }
    boolean hex = match.group(1) != null;
    String text = digits.trim();
    if (hex && text.indexOf('p') < 0 && text.indexOf('P') < 0) {
      text += "p0";
    }
    double value;
    try {
      value = Double.parseDouble(text);
    } catch (NumberFormatException ex) {
      throw new BadInterval(flag, tok);
    }
    if (!Double.isFinite(value) || value < 0.0) {
      throw new BadInterval(flag, tok);
    }
    if (value < Double.MIN_NORMAL) {
      String significand = match.group(hex ? 1 : 2);
      for (int i = 0; i < significand.length(); i++) {
        char c = significand.charAt(i);
        if (c != '0' && c != '.') {
          throw new BadInterval(flag, tok);
        }
      }
    }
    return value;
  }

  /** W299: finite non-negative decimal interval/factor (pinned {@code atof} shapes). */
  private static double parseInterval(String digits, String tok) {
    double v;
    try {
      v = Double.parseDouble(digits);
    } catch (NumberFormatException e) {
      throw refuse("bad interval in " + tok);
    }
    if (Double.isNaN(v) || Double.isInfinite(v) || v < 0.0) {
      throw refuse("bad interval in " + tok);
    }
    return v;
  }

  /** W299: pinned decimal size with optional fraction/suffix ({@code -xr0.125T}). */
  private static long parseDecimalSize(String s, String tok) {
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
      case 't', 'T' -> { mult = 1L << 40; end--; }
      default -> { }
    }
    if (end == 0) {
      throw refuse("bad size in " + tok);
    }
    double v = parseIntervalQuiet(s.substring(0, end), tok);
    double bytes = v * (double) mult;
    if (bytes > (double) Long.MAX_VALUE) {
      throw refuse("bad size in " + tok);
    }
    return Math.round(bytes);
  }

  private static double parseIntervalQuiet(String digits, String tok) {
    try {
      double v = Double.parseDouble(digits);
      if (Double.isNaN(v) || Double.isInfinite(v) || v < 0.0) {
        throw refuse("bad size in " + tok);
      }
      return v;
    } catch (NumberFormatException e) {
      throw refuse("bad size in " + tok);
    }
  }

  private static long parseHex(String digits, String tok) {
    try {
      return Long.parseUnsignedLong(digits, 16);
    } catch (NumberFormatException e) {
      throw refuse("bad hex value in " + tok);
    }
  }

  /** Pinned {@code atof} leading-number prefix for a legacy
   * {@code -I<size>} token (the {@code decodeSize} suffix is not a
   * time unit; {@code -I1k} reads 1.0 seconds). */
  private static double leadingAtofSeconds(String digits, String tok) {
    int end = 0;
    while (end < digits.length() && Character.isDigit(digits.charAt(end))) {
      end++;
    }
    if (end == 0) {
      throw refuse("bad idle GC interval in " + tok);
    }
    try {
      double secs = Double.parseDouble(digits.substring(0, end));
      if (Double.isNaN(secs) || Double.isInfinite(secs) || secs < 0.0) {
        throw refuse("bad idle GC interval in " + tok);
      }
      return secs;
    } catch (NumberFormatException e) {
      throw refuse("bad idle GC interval in " + tok);
    }
  }

  /** Pinned {@code -xb} value: {@code strToStgWord(s, NULL, 0)}
   * base-0 (leading {@code 0x} hex, leading {@code 0} octal, else
   * decimal). Malformed or negative spellings refuse fail-closed
   * rather than wrapping or truncating as raw {@code strtoull} would. */
  private static long parseHeapBase(String digits, String tok) {
    if (digits.isEmpty() || digits.charAt(0) == '-') {
      throw refuse("bad heap base in " + tok);
    }
    try {
      if (digits.length() > 2 && digits.charAt(0) == '0'
          && (digits.charAt(1) == 'x' || digits.charAt(1) == 'X')) {
        return Long.parseUnsignedLong(digits.substring(2), 16);
      }
      if (digits.length() > 1 && digits.charAt(0) == '0') {
        return Long.parseUnsignedLong(digits, 8);
      }
      return Long.parseUnsignedLong(digits, 10);
    } catch (NumberFormatException e) {
      throw refuse("bad heap base in " + tok);
    }
  }

  /**
   * W299 policy refusal (See Note [W299 Pinned Flag Shapes]): pinned
   * {@code errorRtsOptsDisabled} exits {@code EXIT_FAILURE} (1). From a
   * launcher lane ({@code Main}/{@code JarMain} on the startup stack)
   * print the refusal line and exit 1; in-process callers get the
   * fail-closed exception instead.
   */
  private static RuntimeException policyRefused(String detail) {
    String msg = "REFUSED: RtsFlags " + detail;
    boolean launcher = false;
    try {
      launcher = StackWalker.getInstance().walk(frames -> frames.skip(1).limit(16)
          .anyMatch(f -> "ghcjvm.rts.Main".equals(f.getClassName())
              || "ghcjvm.rts.JarMain".equals(f.getClassName())));
    } catch (RuntimeException | Error walkFailed) {
      launcher = false;
    }
    if (launcher) {
      System.err.println("ghc-jvm: " + msg);
      System.err.flush();
      System.exit(1);
    }
    return new IllegalStateException(msg);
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
      throw new BadSize(tok, s);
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
      throw new BadSize(tok, s);
    }
    for (int k = 0; k < end; k++) {
      if (!Character.isDigit(s.charAt(k))) {
        throw new BadSize(tok, s);
      }
    }
    try {
      return Math.multiplyExact(Long.parseLong(s.substring(0, end)), mult);
    } catch (NumberFormatException | ArithmeticException e) {
      throw new BadSize(tok, s);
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
    stkChunkBytes = 0;
    stkChunkBufferBytes = 0;
    initialStkBytes = 0;
    nurseryChunkBytes = 0;
    allocAreaBytes = 0;
    largeAllocBytes = 0;
    maxHeapGraceBytes = 0;
    allocLimitGraceBytes = 0;
    addressSpaceBytes = 0;
    heapSizeAuto = false;
    sweep = false;
    squeezeUpdFrames = true;
    nonmovingGc = false;
    gcStatsMode = 0;
    statsFilePresent = false;
    compactThreshold = 30.0;
    heapBase = 0;
    idleGcDelayNs = 300_000_000L;
    idleWaitSecs = -1;
    idleGcDisabled = false;
    heapSampleSecs = -1;
    ctxtSwitchSecs = -1;
    tickSecs = -1;
    oldGenFactor = -1;
    returnDecayFactor = -1;
    pcFreeHeapPct = -1;
    retainerSecs = -1;
    ccsLengthSecs = -1;
    maxLocalSparks = 0;
    eventlogFile = null;
    rtsoptsMode = RtsoptsMode.ALL;
    bakedPolicyLocked = false;
    launchPropertiesApplied = false;
    envApplied = false;
    eventlogStyles = "";
    traceUser = false;
    StartupEvents.initEventLogging(false);
    ProfReportEmitter.apply(new ProfReportEmitter.RtsProfOptions(false, false, false, null));
  }
}
