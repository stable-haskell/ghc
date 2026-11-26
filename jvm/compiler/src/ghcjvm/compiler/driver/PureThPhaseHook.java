// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.driver;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Objects;
import java.util.Optional;

/**
 * Opt-in {@code PureTH} splice gate for the source-build driver.
 *
 * <p>Plugs the hermetic {@code PureTH} policy (the text-level mirror
 * of {@code PureThImpurityGate} + {@code PureThBcoV2Eval}: no {@code
 * iserv}, no subprocess, no I/O beyond reading the one request
 * source) into the {@link DriverPhaseHooks#beforeFrontend} slot.
 * Sources without splice markers pass through untouched, sources
 * carrying pure splice or quote markers pass through for frontend
 * expansion, and sources naming impure effects ({@code runIO},
 * {@code iserv}, unsafe FFI, filesystem/clock/network probes) fail
 * closed with a {@link HookRefusal} before resource discovery, so a
 * refusal never touches the toolchain and never publishes anything.
 *
 * <p>The gate is immutable, thread-safe, and deterministic: the same
 * source text always yields the same verdict. It never spawns a
 * process, never opens a socket, and never evaluates the splice: it
 * only classifies the source text. Hermetic splice evaluation itself
 * stays in {@code PureThBcoV2Eval}; the frontend splice slot ({@code
 * fphSplicePureTh}) owns expansion.
 *
 * <p>Slice 3 covers the real upstream {@code testsuite/tests/th/}
 * idioms: multi-declaration splices, data and deriving splices,
 * {@code reify} lookups across module imports, and quasiquoters in
 * every position. See Note [PureTH Slice 3 splice shapes] in
 * {@code GhcJvm.Frontend.PureThSplice}.
 *
 * <p>Slice 4 covers the declaration-builder and cross-module
 * environment idioms ({@code instanceD} / {@code dataD} / {@code
 * newtypeD} / {@code tySynD}, {@code qReifyInstances} / {@code
 * qLocation} / {@code qLookupName}, nested typed brackets and
 * splices) and closes the {@code qRunIO} gap. See Note [PureTH Slice
 * 4 declaration and environment shapes] in {@code
 * GhcJvm.Frontend.PureThSplice}.
 *
 * <p>See Note [Frontend PhaseHooks Seam] in PhaseHooks.
 *
 * <p>See Note [DriverPhaseHooks Composition Order] in
 * {@link DriverPhaseHooks}.
 */
public final class PureThPhaseHook implements DriverPhaseHooks {
  /** The shared instance: the hook carries no per-build state. */
  private static final PureThPhaseHook INSTANCE = new PureThPhaseHook();

  private PureThPhaseHook() {}

  /** Returns the shared hook instance. */
  public static PureThPhaseHook instance() {
    return INSTANCE;
  }

  /** Returns the shared instance as {@link DriverPhaseHooks}. */
  public static DriverPhaseHooks hooks() {
    return INSTANCE;
  }

  /**
   * One deterministic impurity finding: the gate category, the
   * offending symbol, and the remediation. Mirrors {@code
   * PureThImpurityGate.ImpurityDiagnosis} without depending on the
   * Haskell package.
   */
  public record ImpurityHit(String category, String symbol, String remediation) {
    /** Rejects null or blank fields: attribution is load-bearing. */
    public ImpurityHit {
      Objects.requireNonNull(category, "category");
      Objects.requireNonNull(symbol, "symbol");
      Objects.requireNonNull(remediation, "remediation");
      if (category.isEmpty()) {
        throw new IllegalArgumentException("category must not be empty");
      }
      if (symbol.isEmpty()) {
        throw new IllegalArgumentException("symbol must not be empty");
      }
      if (remediation.isEmpty()) {
        throw new IllegalArgumentException("remediation must not be empty");
      }
    }
  }

  /** One banned (category, token, remediation) triple, scan order. */
  private record BannedToken(String category, String token, String remediation) {}

  /**
   * Banned triples in deterministic scan order: the text-level
   * mirror of the {@code PureThImpurityGate} banned-name table with
   * the same categories and remediation advice.
   */
  private static final List<BannedToken> BANNED_TOKENS = List.of(
      new BannedToken("CatRunIO", "runIO",
          "runIO executes arbitrary IO at compile time; express the splice as a pure expression"),
      new BannedToken("CatRunIO", "runQ",
          "runQ escapes the quotation context; keep splices inside a single quotation"),
      new BannedToken("CatRunIO", "qRunIO",
          "qRunIO executes arbitrary IO at compile time; express the splice as a pure expression"),
      new BannedToken("CatFileIO", "qAddDependentFile",
          "file dependencies require filesystem access; inline the content instead"),
      new BannedToken("CatFileIO", "qAddTempFile",
          "temporary files require filesystem access; compute the content purely"),
      new BannedToken("CatFileIO", "qAddForeignFilePath",
          "foreign file paths require filesystem access; link the object outside the splice"),
      new BannedToken("CatFileIO", "qAddCorePlugin",
          "compiler plugins are host toolchain effects; disable plugin loading in splices"),
      new BannedToken("CatFileIO", "readFile",
          "file reads are IO; inline the content instead"),
      new BannedToken("CatFileIO", "writeFile",
          "file writes are IO; return the content as a quotation"),
      new BannedToken("CatDirIO", "getDirectoryContents",
          "directory reads are IO; enumerate inputs outside the splice"),
      new BannedToken("CatDirIO", "listDirectory",
          "directory reads are IO; enumerate inputs outside the splice"),
      new BannedToken("CatDirIO", "createDirectory",
          "directory writes are IO; create outputs outside the splice"),
      new BannedToken("CatDirIO", "getCurrentDirectory",
          "working-directory probes are IO; pass paths in explicitly"),
      new BannedToken("CatEnvIO", "getEnv",
          "environment probes are IO; pass configuration in explicitly"),
      new BannedToken("CatEnvIO", "lookupEnv",
          "environment probes are IO; pass configuration in explicitly"),
      new BannedToken("CatClockIO", "getCurrentTime",
          "clock reads are nondeterministic; fix timestamps outside the splice"),
      new BannedToken("CatClockIO", "getPOSIXTime",
          "clock reads are nondeterministic; fix timestamps outside the splice"),
      new BannedToken("CatNetworkIO", "socket",
          "network access is forbidden in splices; fetch inputs before expansion"),
      new BannedToken("CatNetworkIO", "getAddrInfo",
          "DNS lookups are IO; resolve hosts outside the splice"),
      new BannedToken("CatProcessIO", "readProcess",
          "subprocesses are forbidden in splices; compute the value purely"),
      new BannedToken("CatProcessIO", "callProcess",
          "subprocesses are forbidden in splices; compute the value purely"),
      new BannedToken("CatProcessIO", "createProcess",
          "subprocesses are forbidden in splices; compute the value purely"),
      new BannedToken("CatForeignPtr", "Foreign.Ptr",
          "raw pointers cannot cross the hermetic boundary; use pure values"),
      new BannedToken("CatForeignPtr", "FunPtr",
          "function pointers are native code addresses; use pure values"),
      new BannedToken("CatForeignPtr", "Addr#",
          "raw addresses are target-specific; use pure values"),
      new BannedToken("CatStorable", "Storable",
          "Storable describes host memory layout; use platform-independent encodings"),
      new BannedToken("CatStorable", "sizeOf",
          "host layout queries are target-specific; use fixed 64-bit abstract semantics"),
      new BannedToken("CatStorable", "peek",
          "memory reads are IO and layout-dependent; use pure values"),
      new BannedToken("CatStorable", "poke",
          "memory writes are IO and layout-dependent; use pure values"),
      new BannedToken("CatWordSizeProbe", "bitSize",
          "host word-size probes are target-specific; use fixed 64-bit abstract semantics"),
      new BannedToken("CatWordSizeProbe", "finiteBitSize",
          "host word-size probes are target-specific; use fixed 64-bit abstract semantics"),
      new BannedToken("CatSystemInfo", "System.Info",
          "host toolchain probes are target-specific; write platform-independent splices"),
      new BannedToken("CatSystemInfo", "compilerVersion",
          "toolchain probes are target-specific; pin versions outside the splice"),
      new BannedToken("CatForeignImport", "foreign import",
          "foreign imports are host effects; express the computation in pure Haskell"),
      new BannedToken("CatForeignImport", "foreign export",
          "foreign exports are host effects; express the computation in pure Haskell"),
      new BannedToken("CatIservRpc", "iserv",
          "external interpreter round-trips are forbidden; evaluation stays inside BCOv2"),
      new BannedToken("CatIservRpc", "dlopen",
          "dynamic loading is a host effect; link libraries outside the splice"),
      new BannedToken("CatUnsafePerform", "unsafePerformIO",
          "unsafe IO escapes the hermetic boundary; express the splice purely"),
      new BannedToken("CatUnsafePerform", "unsafeDupablePerformIO",
          "unsafe IO escapes the hermetic boundary; express the splice purely"),
      new BannedToken("CatUnsafePerform", "unsafeInterleaveIO",
          "lazy IO escapes the hermetic boundary; express the splice purely"),
      new BannedToken("CatFileIO", "appendFile",
          "file writes are IO; return the content as a quotation"),
      new BannedToken("CatFileIO", "withFile",
          "file handles are IO; inline the content instead"),
      new BannedToken("CatFileIO", "openFile",
          "file handles are IO; inline the content instead"),
      new BannedToken("CatFileIO", "hGetContents",
          "file reads are IO; inline the content instead"),
      new BannedToken("CatFileIO", "hPutStr",
          "file writes are IO; return the content as a quotation"),
      new BannedToken("CatFileIO", "doesFileExist",
          "filesystem probes are IO; fix the answer at the splice site"),
      new BannedToken("CatFileIO", "getFileSize",
          "filesystem probes are IO; fix the answer at the splice site"),
      new BannedToken("CatDirIO", "doesDirectoryExist",
          "filesystem probes are IO; fix the answer at the splice site"),
      new BannedToken("CatDirIO", "setCurrentDirectory",
          "working-directory effects are IO; pass paths in explicitly"),
      new BannedToken("CatEnvIO", "getEnvironment",
          "environment probes are IO; pass configuration in explicitly"),
      new BannedToken("CatEnvIO", "setEnv",
          "environment effects are IO; configure the build outside the splice"),
      new BannedToken("CatClockIO", "getCPUTime",
          "clock reads are nondeterministic; fix timestamps outside the splice"),
      new BannedToken("CatNetworkIO", "connect",
          "network access is forbidden in splices; fetch inputs before expansion"),
      new BannedToken("CatNetworkIO", "simpleHttp",
          "network access is forbidden in splices; fetch inputs before expansion"),
      new BannedToken("CatProcessIO", "readCreateProcess",
          "subprocesses are forbidden in splices; compute the value purely"),
      new BannedToken("CatProcessIO", "getProcessID",
          "process probes are IO; fix the answer at the splice site"),
      new BannedToken("CatForeignPtr", "Foreign.ForeignPtr",
          "finalizers run IO; use pure values"),
      new BannedToken("CatForeignPtr", "Foreign.StablePtr",
          "stable pointers pin host objects; use pure values"),
      new BannedToken("CatForeignPtr", "Ptr",
          "raw pointers cannot cross the hermetic boundary; use pure values"),
      new BannedToken("CatStorable", "alignment",
          "host layout queries are target-specific; use fixed 64-bit abstract semantics"),
      new BannedToken("CatStorable", "peekByteOff",
          "memory reads are IO and layout-dependent; use pure values"),
      new BannedToken("CatStorable", "pokeByteOff",
          "memory writes are IO and layout-dependent; use pure values"),
      new BannedToken("CatWordSizeProbe", "bitSizeMaybe",
          "host word-size probes are target-specific; use fixed 64-bit abstract semantics"),
      new BannedToken("CatWordSizeProbe", "wordSizeAsInt",
          "host word-size probes are target-specific; use fixed 64-bit abstract semantics"),
      new BannedToken("CatWordSizeProbe", "intSizeInBits",
          "host word-size probes are target-specific; use fixed 64-bit abstract semantics"),
      new BannedToken("CatEndiannessProbe", "getSystemEndianness",
          "endianness probes are target-specific; use fixed little-endian abstract semantics"),
      new BannedToken("CatEndiannessProbe", "targetByteOrder",
          "endianness probes are target-specific; use fixed little-endian abstract semantics"),
      new BannedToken("CatIservRpc", "dlsym",
          "dynamic loading is a host effect; link libraries outside the splice"));

  /** Splice and quotation markers that require {@code PureTH} attention. */
  private static final List<String> SPLICE_TOKENS = List.of(
      "$(", "$$(", "[|", "[e|", "[d|", "[t|", "[p|", "[||");

  /** The blessed pure quasi-quoters: the exact set the impurity gate allows. */
  private static final List<String> BLESSED_QUOTERS = List.of("sql", "regex", "uri", "fmt");

  /** Single-letter quote brackets are quotation kinds, not quoters. */
  private static final List<String> QUOTE_KINDS = List.of("e", "d", "t", "p");

  /**
   * Declaration-builder vocabulary covered by Slice 4 (See Note
   * [PureTH Slice 4 declaration and environment shapes] in {@code
   * GhcJvm.Frontend.PureThSplice}): builders that lower to pure
   * {@code [Dec]} groups. Naming one alongside a splice marker stays
   * pure; only a banned token refuses.
   */
  private static final List<String> PURE_DECL_BUILDERS =
      List.of("instanceD", "dataD", "newtypeD", "tySynD");

  /**
   * Cross-module environment-query vocabulary covered by Slice 4
   * (See Note [PureTH Slice 4 declaration and environment shapes] in
   * {@code GhcJvm.Frontend.PureThSplice}): queries over the
   * already-loaded interface environment. Pure symbol lookups, so
   * they pass; only a banned token refuses.
   */
  private static final List<String> PURE_ENV_QUERIES =
      List.of("qReifyInstances", "qLocation", "qLookupName", "qReify");

  /**
   * Whether the source carries any splice or quotation marker. A
   * quasi-quote {@code [name|...|]} counts as a marker as well.
   */
  public static boolean hasSpliceMarkers(String source) {
    Objects.requireNonNull(source, "source");
    for (String token : SPLICE_TOKENS) {
      if (source.contains(token)) {
        return true;
      }
    }
    return findQuasiQuoter(source) != null;
  }

  /**
   * The first impurity finding in deterministic scan order, if any:
   * banned tokens first, then unknown quasi-quoters, then ill-scoped
   * splice shapes (See Note [PureTH Slice 3 splice shapes] in {@code
   * GhcJvm.Frontend.PureThSplice}). Empty means the source is clean
   * for hermetic splice expansion.
   */
  public static Optional<ImpurityHit> findImpurity(String source) {
    Objects.requireNonNull(source, "source");
    for (BannedToken banned : BANNED_TOKENS) {
      if (tokenHit(banned.token(), source)) {
        return Optional.of(
            new ImpurityHit(banned.category(), banned.token(), banned.remediation()));
      }
    }
    String quoter = findQuasiQuoter(source);
    if (quoter != null && !BLESSED_QUOTERS.contains(quoter)) {
      return Optional.of(new ImpurityHit("CatRunIO", "quasiquoter " + quoter,
          "unknown quasi-quoters may run arbitrary IO at compile time;"
              + " use one of sql, regex, uri, fmt"));
    }
    return findIllScoped(source);
  }

  /**
   * Ill-scoped splice shapes (See Note [PureTH Slice 3 splice shapes]
   * in {@code GhcJvm.Frontend.PureThSplice}): the empty splice and the
   * unclosed quasi-quote. Neither occurs in a real program; both fail
   * closed as {@code CatRunIO}.
   */
  static Optional<ImpurityHit> findIllScoped(String source) {
    Objects.requireNonNull(source, "source");
    if (hasEmptySplice(source)) {
      return Optional.of(new ImpurityHit("CatRunIO", "empty splice",
          "empty splices carry no payload;"
              + " splice a pure expression, quotation, or declaration group instead"));
    }
    if (hasUnclosedQuasi(source)) {
      return Optional.of(new ImpurityHit("CatRunIO", "unclosed quasiquoter",
          "every quasi-quote needs a closing |]; close the bracket or drop the marker"));
    }
    return Optional.empty();
  }

  /**
   * Whether the source carries an empty splice ({@code $( )} or {@code
   * $$( )}): a splice marker whose payload is only whitespace. Real
   * splices always carry a payload; the empty shape is ill-scoped.
   */
  static boolean hasEmptySplice(String source) {
    for (int i = 0; i < source.length(); i++) {
      if (source.charAt(i) != '$') {
        continue;
      }
      int j = i + 1;
      if (j < source.length() && source.charAt(j) == '$') {
        j++;
      }
      if (j < source.length() && source.charAt(j) == '(') {
        int k = j + 1;
        while (k < source.length() && isBlank(source.charAt(k))) {
          k++;
        }
        if (k < source.length() && source.charAt(k) == ')') {
          return true;
        }
      }
    }
    return false;
  }

  /**
   * Whether the source opens a quasi-quote that never closes: a
   * {@code [name|}, quote-kind {@code [e|}-style, or {@code [|} opener
   * with no later {@code |]}. Every real quotation closes; the
   * unclosed shape is ill-scoped.
   */
  static boolean hasUnclosedQuasi(String source) {
    for (int i = 0; i < source.length(); i++) {
      if (source.charAt(i) != '[') {
        continue;
      }
      int j = i + 1;
      if (j < source.length() && source.charAt(j) == '|') {
        if (!source.substring(j + 1).contains("|]")) {
          return true;
        }
        continue;
      }
      if (j < source.length() && isQuoterHead(source.charAt(j))) {
        int k = j + 1;
        while (k < source.length() && isQuoterTail(source.charAt(k))) {
          k++;
        }
        if (k < source.length() && source.charAt(k) == '|'
            && !source.substring(k + 1).contains("|]")) {
          return true;
        }
      }
    }
    return false;
  }

  /** Blank splice-payload characters. */
  private static boolean isBlank(char c) {
    return c == ' ' || c == '\t' || c == '\n' || c == '\r';
  }

  /**
   * Whether the source nests typed quotation or typed splicing (See
   * Note [PureTH Slice 4 declaration and environment shapes] in
   * {@code GhcJvm.Frontend.PureThSplice}): two typed brackets, two
   * typed splices, or a mixed typed bracket/splice pair. Every
   * nested shape is still splice-marked, so the verdict stays with
   * {@link #findImpurity}.
   */
  static boolean hasNestedTyped(String source) {
    Objects.requireNonNull(source, "source");
    return countToken("[||", source) >= 2
        || countToken("$$(", source) >= 2
        || (source.contains("[||") && source.contains("$$("));
  }

  /** Counts non-overlapping occurrences of a token. */
  static int countToken(String token, String source) {
    int count = 0;
    int from = 0;
    while (true) {
      int at = source.indexOf(token, from);
      if (at < 0) {
        return count;
      }
      count++;
      from = at + token.length();
    }
  }

  /**
   * Classifies one source text: marker-free and pure-splice sources
   * pass; impure sources fail closed with an attributed refusal.
   */
  public static Optional<HookRefusal> evaluateSource(String moduleName, String source) {
    Objects.requireNonNull(moduleName, "moduleName");
    Objects.requireNonNull(source, "source");
    if (!hasSpliceMarkers(source)) {
      return Optional.empty();
    }
    Optional<ImpurityHit> hit = findImpurity(source);
    if (hit.isEmpty()) {
      return Optional.empty();
    }
    ImpurityHit found = hit.get();
    return Optional.of(new HookRefusal("beforeFrontend",
        "pureth: module " + moduleName + " refused [" + found.category() + "] "
            + found.symbol() + " -- " + found.remediation() + " (no iserv)"));
  }

  /**
   * Pre-frontend gate: classifies the request source and fails closed
   * on impure splices before resource discovery. An unreadable source
   * passes: the frontend owns the genuine missing-file diagnostic and
   * this gate must not mask it.
   */
  @Override
  public Optional<HookRefusal> beforeFrontend(FrontendStageContext context) {
    Objects.requireNonNull(context, "context");
    Path source =
        context.request().invocationCwd().resolve(context.request().sourceSpelling());
    String text;
    try {
      text = Files.readString(source, StandardCharsets.UTF_8);
    } catch (IOException | RuntimeException e) {
      return Optional.empty();
    }
    return evaluateSource(moduleNameOf(context.request().sourceSpelling()), text);
  }

  /** Derives a module name from the source spelling for attribution. */
  static String moduleNameOf(String spelling) {
    String base = Path.of(spelling).getFileName().toString();
    if (base.endsWith(".hs")) {
      return base.substring(0, base.length() - 3);
    }
    if (base.endsWith(".lhs")) {
      return base.substring(0, base.length() - 4);
    }
    return base;
  }

  /**
   * Token match with identifier boundaries: the characters around the
   * match must not be identifier characters (qualification dots are
   * allowed, so {@code M.runIO} still matches {@code runIO}).
   */
  static boolean tokenHit(String token, String source) {
    int from = 0;
    while (true) {
      int at = source.indexOf(token, from);
      if (at < 0) {
        return false;
      }
      boolean leftOk = at == 0 || !isTokenChar(source.charAt(at - 1));
      int end = at + token.length();
      boolean rightOk = end >= source.length() || !isTokenChar(source.charAt(end));
      if (leftOk && rightOk) {
        return true;
      }
      from = at + 1;
    }
  }

  /** Identifier characters for boundary purposes (dots excluded). */
  private static boolean isTokenChar(char c) {
    return (c >= 'a' && c <= 'z')
        || (c >= 'A' && c <= 'Z')
        || (c >= '0' && c <= '9')
        || c == '_'
        || c == '\''
        || c == '#';
  }

  /** The first quasi-quoter name in the source, if any. */
  static String findQuasiQuoter(String source) {
    for (int i = 0; i < source.length(); i++) {
      if (source.charAt(i) != '[') {
        continue;
      }
      int j = i + 1;
      if (j >= source.length() || !isQuoterHead(source.charAt(j))) {
        continue;
      }
      int k = j + 1;
      while (k < source.length() && isQuoterTail(source.charAt(k))) {
        k++;
      }
      if (k >= source.length() || source.charAt(k) != '|') {
        continue;
      }
      String name = source.substring(j, k);
      if (QUOTE_KINDS.contains(name)) {
        continue;
      }
      return name;
    }
    return null;
  }

  private static boolean isQuoterHead(char c) {
    return (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z');
  }

  private static boolean isQuoterTail(char c) {
    return isQuoterHead(c) || (c >= '0' && c <= '9') || c == '_' || c == '\'';
  }

  /**
   * All banned tokens in scan order, for the check harness. The
   * returned list is a copy; mutating it never affects the gate.
   */
  static List<String[]> bannedTokensForCheck() {
    ArrayList<String[]> rows = new ArrayList<>(BANNED_TOKENS.size());
    for (BannedToken banned : BANNED_TOKENS) {
      rows.add(new String[] {banned.category(), banned.token(), banned.remediation()});
    }
    return List.copyOf(rows);
  }

  /**
   * Declaration builders covered by Slice 4, for the check harness.
   * The returned list is a copy; mutating it never affects the gate.
   */
  static List<String> pureDeclBuildersForCheck() {
    return List.copyOf(PURE_DECL_BUILDERS);
  }

  /**
   * Environment queries covered by Slice 4, for the check harness.
   * The returned list is a copy; mutating it never affects the gate.
   */
  static List<String> pureEnvQueriesForCheck() {
    return List.copyOf(PURE_ENV_QUERIES);
  }
}
