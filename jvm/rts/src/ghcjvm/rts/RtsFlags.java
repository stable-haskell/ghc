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
 * ones, so {@link #applyEnv} runs before {@link #parse}.
 *
 * <p>Executed shapes (everything else refuses fail-closed, never silently
 * dropped): {@code -G<n>} generations (pinned default 2, minimum 1);
 * {@code -c[<threshold>]} compacting GC (acknowledged: HotSpot owns
 * collection and compact regions are simulated objects here, so the flag
 * is observably a no-op beyond {@link #compactGc()}); {@code -l<styles>}
 * eventlog (enables the {@link TraceSink} user-event gate, the native
 * {@code -ls} lane); {@code -A<size>} allocation area (acknowledged and
 * dropped, same HotSpot rationale as {@code -G}). Profiling/stack shapes
 * keep their existing {@code -Dghcjvm.rts.prof|xc|profOutput|stackLimit}
 * lanes and are not re-parsed here.
 *
 * <p>The packaged lane does <em>not</em> bracket-parse argv: the testsuite
 * wrapper owns bracket translation there (a consumed {@code --RTS} makes
 * post-bracket {@code +RTS} tokens genuine program args). {@link JarMain}
 * instead honours {@link #applyEnv} and {@link #applyLaunchProperties}
 * ({@code -Dghcjvm.rts.eventlog}, {@code -Dghcjvm.rts.generations},
 * {@code -Dghcjvm.rts.compactGc}), applied env-first so the wrapper's
 * argv-derived properties override {@code GHCRTS} exactly as command-line
 * options override the environment natively.
 */
public final class RtsFlags {
  private RtsFlags() {}

  /** Pinned default {@code GcFlags.generations}. */
  static final int DEFAULT_GENERATIONS = 2;

  private static volatile int generations = DEFAULT_GENERATIONS;
  private static volatile boolean compactGc;
  private static volatile String eventlogStyles = "";

  /** Current {@code -G<n>} generations value (pinned default {@link #DEFAULT_GENERATIONS}). */
  static int generations() {
    return generations;
  }

  /** Whether {@code -c} (compacting GC) was requested; execution is HotSpot-owned. */
  static boolean compactGc() {
    return compactGc;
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
    applyEnv(System.getenv("GHCRTS"));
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
   * {@code -Dghcjvm.rts.generations=<n>} and
   * {@code -Dghcjvm.rts.compactGc=true} (packaged lane; see class doc).
   * Malformed values refuse fail-closed.
   */
  static void applyLaunchProperties() {
    String gens = System.getProperty("ghcjvm.rts.generations");
    if (gens != null) {
      generations = parseGenerations(gens, "-Dghcjvm.rts.generations");
    }
    String compact = System.getProperty("ghcjvm.rts.compactGc");
    if (compact != null) {
      if (!"true".equals(compact) && !"false".equals(compact)) {
        throw refuse("bad -Dghcjvm.rts.compactGc value " + compact);
      }
      compactGc = "true".equals(compact);
    }
    String ev = System.getProperty("ghcjvm.rts.eventlog");
    if (ev != null && !"false".equals(ev)) {
      if (!"true".equals(ev)) {
        throw refuse("bad -Dghcjvm.rts.eventlog value " + ev);
      }
      enableEventlog("");
    }
  }

  /** Applies one in-bracket RTS token; unknown shapes refuse. */
  private static void applyFlag(String tok) {
    if (tok.startsWith("-G")) {
      generations = parseGenerations(tok.substring(2), tok);
    } else if (tok.equals("-c") || tok.startsWith("-c")) {
      String rest = tok.substring(2);
      if (!rest.isEmpty()) {
        try {
          Double.parseDouble(rest);
        } catch (NumberFormatException e) {
          throw refuse("bad compact threshold in " + tok);
        }
      }
      compactGc = true;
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
    StartupEvents.initEventLogging(true);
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

  private static IllegalStateException refuse(String detail) {
    return new IllegalStateException("REFUSED: RtsFlags " + detail);
  }

  /** Test support: restores pinned defaults and disables the eventlog gate. */
  static void resetForTest() {
    generations = DEFAULT_GENERATIONS;
    compactGc = false;
    eventlogStyles = "";
    StartupEvents.initEventLogging(false);
  }
}
