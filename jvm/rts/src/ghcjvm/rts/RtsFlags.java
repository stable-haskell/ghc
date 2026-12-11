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
 * HotSpot rationale as {@code -G}). Profiling/stack shapes keep their
 * existing {@code -Dghcjvm.rts.prof|xc|profOutput|stackLimit} lanes and
 * are not re-parsed here.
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
  private static volatile int flags;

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
    int i = 0;
    while (i < args.size()) {
      String tok = args.get(i++);
      if (tok == null) {
        throw new IllegalStateException("REFUSED: RtsFlags.parse with null arg");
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
      if ("+RTS".equals(tok)) {
        rtsMode = true;
        continue;
      }
      if ("-RTS".equals(tok)) {
        rtsMode = false;
        continue;
      }
      if (rtsMode) {
        applyFlag(tok);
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
    String gens = System.getProperty("ghcjvm.rts.generations");
    if (gens != null) {
      generations = parseGenerations(gens, "-Dghcjvm.rts.generations");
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
    } else if (tok.equals("-c") || tok.startsWith("-c")) {
      String rest = tok.substring(2);
      if (!rest.isEmpty()) {
        try {
          Double.parseDouble(rest);
        } catch (NumberFormatException e) {
          throw refuse("bad compact threshold in " + tok);
        }
      }
      setFlag(FLAG_COMPACT_GC, true);
    } else if (tok.startsWith("-l")) {
      String styles = tok.substring(2);
      for (int k = 0; k < styles.length(); k++) {
        if (!Character.isLetter(styles.charAt(k))) {
          throw refuse("bad eventlog styles in " + tok);
        }
      }
      enableEventlog(styles);
    } else if (tok.startsWith("-A") && tok.length() > 2) {
      // Allocation-area GC hint: acknowledged, HotSpot owns collection.
      parseSize(tok.substring(2), tok);
    } else {
      throw refuse("unsupported RTS flag " + tok);
    }
  }

  private static void enableEventlog(String styles) {
    eventlogStyles = styles;
    // W286-e15: arm the TraceSink gate only on the false->true transition;
    // repeated -l tokens update the styles without a redundant re-arm.
    if ((flags & FLAG_EVENTLOG) == 0) {
      setFlag(FLAG_EVENTLOG, true);
      StartupEvents.initEventLogging(true);
    }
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

  /** Validates a pinned {@code decodeSize} shape (digits + optional unit suffix). */
  private static void parseSize(String s, String tok) {
    int k = 0;
    while (k < s.length() && Character.isDigit(s.charAt(k))) {
      k++;
    }
    if (k == 0 || k != s.length() && k != s.length() - 1) {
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
    launchPropertiesApplied = false;
    envApplied = false;
    eventlogStyles = "";
    StartupEvents.initEventLogging(false);
  }
}
