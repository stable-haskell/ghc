// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.driver;

import ghcjvm.compiler.SourceDriver;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Deque;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;
import java.util.Set;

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
 * <p>Slice 5 carries {@code -XCPP} through the file gate and across
 * module boundaries: inactive conditional groups are dropped the way
 * the oracle drops them, object-like macros expand before the scan,
 * and sibling sources ({@code import}s, quote-{@code #include}s)
 * are classified too. See Note [PureTH Slice 5 CPP and
 * multi-module shapes] in {@code
 * GhcJvm.Frontend.PureThSplice}.
 *
 * <p>Slice 6 deepens the quasiquote and dependency coverage and
 * threads header defines across dependent modules: the {@code
 * quotePat} direction expands blessed quasiquotes in pattern
 * position, {@code qAddTopDecls} is named as the pure
 * declaration-metadata vocabulary it already is, {@code
 * qAddDependentFile} passes on in-sandbox relative paths and fails
 * closed everywhere else, and header {@code #define}s thread into
 * the including file's gate environment the way the oracle's textual
 * inclusion does. See Note [PureTH Slice 6 quasiquote directions and
 * header defines] in {@code
 * GhcJvm.Frontend.PureThSplice}.
 *
 * <p>Slice 7 closes the typed-TH and finalizer gaps and names the
 * multi-unit cache key: cross-module typed quote/splice chains
 * ({@code [|| ... ||]} exported as {@code Code Q} and spliced with
 * {@code $$(...)} , including macro-fed payloads under {@code
 * -XCPP}) pass once their payload is pure, {@code qReifyFixity}
 * passes as the pure fixity lookup it is, {@code qAddModFinalizer}
 * fails closed under {@code CatRunIO}, and {@link #unitCacheKey}
 * renders the deterministic per-unit cache key. See Note [PureTH
 * Slice 7 typed chains, fixity, and unit keys] in {@code
 * GhcJvm.Frontend.PureThSplice}.
 *
 * <p>Slice 8 names the name-hygiene vocabulary, joins backslash
 * continuations into logical lines, and decides Cabal-style {@code
 * MIN_VERSION_<pkg>} conditionals over threaded {@code VERSION_<pkg>}
 * triples. See Note [PureTH Slice 8 name hygiene and versioned CPP]
 * in {@code GhcJvm.Frontend.PureThSplice}.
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
      new BannedToken("CatRunIO", "qAddModFinalizer",
          "module finalizers schedule arbitrary Q after typechecking; inline the declarations instead"),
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
   * Fixity-query vocabulary covered by Slice 7 (See Note [PureTH
   * Slice 7 typed chains, fixity, and unit keys] in {@code
   * GhcJvm.Frontend.PureThSplice}): the pure {@code Quasi} fixity
   * lookup over the loaded interface environment. Naming it
   * alongside a splice marker stays pure; only a banned token
   * refuses. The Slice 4 environment-query list is untouched: older
   * slices pin its exact contents.
   */
  private static final List<String> PURE_FIXITY_QUERIES = List.of("qReifyFixity");

  /**
   * Name-hygiene vocabulary covered by Slice 8 (See Note [PureTH
   * Slice 8 name hygiene and versioned CPP] in {@code
   * GhcJvm.Frontend.PureThSplice}): the pure name constructors and
   * cross-module name queries Stackage packages freshen binders and
   * reify declarations with. Naming one alongside a splice marker
   * stays pure; only a banned token refuses. Older vocabulary lists
   * are untouched: earlier slices pin their exact contents.
   */
  private static final List<String> PURE_NAME_QUERIES = List.of(
      "mkName", "newName", "qNewName", "lookupTypeName", "lookupValueName",
      "reifyType", "reifyRoles");

  /**
   * Quasiquote-direction vocabulary covered by Slice 6 (See Note
   * [PureTH Slice 6 quasiquote directions and header defines] in
   * {@code GhcJvm.Frontend.PureThSplice}): blessed quasiquotes
   * expand in expression position ({@code quoteExp}) and in pattern
   * position ({@code quotePat}). Naming one alongside a splice
   * marker stays pure; only a banned token or an unknown quoter
   * refuses.
   */
  private static final List<String> PURE_QUASI_DIRECTIONS =
      List.of("quoteExp", "quotePat");

  /**
   * Top-level declaration vocabulary covered by Slice 6 (See Note
   * [PureTH Slice 6 quasiquote directions and header defines] in
   * {@code GhcJvm.Frontend.PureThSplice}): {@code qAddTopDecls} is
   * pure declaration metadata lowered like any quoted declaration
   * group. Naming it alongside a splice marker stays pure; only a
   * banned token refuses.
   */
  private static final List<String> PURE_TOP_DECLS = List.of("qAddTopDecls");

  /** Column-zero CPP directive words: the vocabulary the oracle honours. */
  private static final List<String> CPP_DIRECTIVE_WORDS = List.of(
      "define", "undef", "ifdef", "ifndef", "if", "elif", "else", "endif",
      "include", "import", "line", "error", "warning", "pragma",
      "ident", "sccs", "assert", "unassert");

  /** Bound on sibling sources classified per build: termination, never a pass. */
  private static final int MAX_SIBLING_FILES = 128;

  /** Bound on headers folded into one compilation unit: termination, never a pass. */
  private static final int MAX_THREADED_HEADERS = 128;

  /** Depth cap for nested header threading: termination, never a pass. */
  private static final int MAX_THREAD_DEPTH = 8;

  /** One conditional-group frame: outer conjunction, taken, else-seen, live. */
  private record CondFrame(boolean outer, boolean taken, boolean sawElse, boolean active) {}

  /**
   * The gate define environment: object-like bodies expand, function-like
   * names are only defined for conditionals, and insertion order reports
   * file-local defines deterministically.
   */
  static final class CppDefineEnv {
    final Map<String, String> objects = new LinkedHashMap<>();
    final Set<String> functionLike = new LinkedHashSet<>();
    final List<String> order = new ArrayList<>();

    boolean isDefined(String name) {
      return objects.containsKey(name) || functionLike.contains(name);
    }

    void defineObject(String name, String body) {
      if (!objects.containsKey(name) && !functionLike.contains(name)) {
        order.add(name);
      }
      functionLike.remove(name);
      objects.put(name, body);
    }

    void defineFunction(String name) {
      if (!objects.containsKey(name) && !functionLike.contains(name)) {
        order.add(name);
      }
      objects.remove(name);
      functionLike.add(name);
    }

    void undefine(String name) {
      objects.remove(name);
      functionLike.remove(name);
    }

    CppDefineEnv copy() {
      CppDefineEnv dup = new CppDefineEnv();
      dup.objects.putAll(objects);
      dup.functionLike.addAll(functionLike);
      dup.order.addAll(order);
      return dup;
    }
  }

  /** One gate pass: emitted lines, active includes, env, conditional stack. */
  private static final class GatePass {
    final List<String> out = new ArrayList<>();
    final List<String> includes = new ArrayList<>();
    final CppDefineEnv env;
    final Deque<CondFrame> stack = new ArrayDeque<>();

    GatePass(CppDefineEnv env) {
      this.env = env;
    }

    boolean live() {
      for (CondFrame frame : stack) {
        if (!frame.active()) {
          return false;
        }
      }
      return true;
    }
  }

  /**
   * Whether the source carries a column-zero CPP directive: a {@code #}
   * that is the very first character of a line, followed by a known
   * directive word. Mirrors the Haskell {@code hasCppDirectives}.
   */
  public static boolean hasCppDirectives(String source) {
    Objects.requireNonNull(source, "source");
    for (String line : joinLogicalLines(linesOf(source))) {
      if (isDirectiveLine(line)) {
        return true;
      }
    }
    return false;
  }

  /** Whether one line is a column-zero CPP directive line. */
  static boolean isDirectiveLine(String line) {
    if (line.isEmpty() || line.charAt(0) != '#') {
      return false;
    }
    String[] word = directiveWordAfter(line.substring(1));
    return CPP_DIRECTIVE_WORDS.contains(word[0]);
  }

  /** Splits the directive word off the text after {@code #}. */
  static String[] directiveWordAfter(String rest) {
    int i = 0;
    while (i < rest.length() && isBlank(rest.charAt(i))) {
      i++;
    }
    int j = i;
    while (j < rest.length() && isGateNameChar(rest.charAt(j))) {
      j++;
    }
    return new String[] {rest.substring(i, j), rest.substring(j)};
  }

  /**
   * Whether the source enables CPP through a {@code LANGUAGE} pragma
   * (the upstream {@code {-# LANGUAGE CPP #-}} pattern).
   */
  public static boolean hasCppPragma(String source) {
    Objects.requireNonNull(source, "source");
    for (String line : linesOf(source)) {
      if (line.contains("{-#")) {
        boolean language = false;
        boolean cpp = false;
        for (String token : line.split("\\s+")) {
          if (token.equals("LANGUAGE")) {
            language = true;
          }
          if (token.replace(",", "").equals("CPP")) {
            cpp = true;
          }
        }
        if (language && cpp) {
          return true;
        }
      }
    }
    return false;
  }

  /**
   * File-local defines in first-seen order (object-like and
   * function-like alike).
   */
  public static List<String> cppFileDefines(String source) {
    Objects.requireNonNull(source, "source");
    GatePass pass = runGatePass(new CppDefineEnv(), source);
    List<String> live = new ArrayList<>();
    for (String name : pass.env.order) {
      if (pass.env.isDefined(name)) {
        live.add(name);
      }
    }
    return List.copyOf(live);
  }

  /**
   * The gate text: live content lines with object-like macros expanded,
   * joined back for the banned-table scan. Directive-free sources are
   * returned with normalized line breaks only.
   */
  public static String expandCppForGate(CppDefineEnv predefined, String source) {
    Objects.requireNonNull(predefined, "predefined");
    Objects.requireNonNull(source, "source");
    GatePass pass = runGatePass(predefined.copy(), source);
    return String.join("\n", pass.out) + (pass.out.isEmpty() ? "" : "\n");
  }

  /**
   * Active includes in source order (quote and angle alike; the driver
   * resolves them against the source parent and {@code -I} dirs).
   */
  public static List<String> activeIncludes(CppDefineEnv predefined, String source) {
    Objects.requireNonNull(predefined, "predefined");
    Objects.requireNonNull(source, "source");
    GatePass pass = runGatePass(predefined.copy(), source);
    return List.copyOf(pass.includes);
  }

  /** Quote- and angle-includes active under the file-local defines. */
  public static List<String> includedFiles(String source) {
    Objects.requireNonNull(source, "source");
    return activeIncludes(new CppDefineEnv(), source);
  }

  /** Runs the single gate pass over every logical line. */
  static GatePass runGatePass(CppDefineEnv env, String source) {
    GatePass pass = new GatePass(env);
    for (String line : joinLogicalLines(linesOf(source))) {
      gateLine(pass, line);
    }
    return pass;
  }

  /**
   * Joins backslash-continued physical lines into logical lines, the
   * way the oracle parses them before it looks for directives (See
   * Note [PureTH Slice 8 name hygiene and versioned CPP] in {@code
   * GhcJvm.Frontend.PureThSplice}): a trailing {@code \} run of odd
   * length deletes one backslash and joins the next line; an even
   * run (an escaped backslash) never joins. A trailing continuation
   * with no next line keeps the line minus the joining backslash.
   */
  static List<String> joinLogicalLines(List<String> physical) {
    ArrayList<String> logical = new ArrayList<>(physical.size());
    int i = 0;
    while (i < physical.size()) {
      String current = physical.get(i);
      StringBuilder joined = new StringBuilder(current);
      i++;
      while (endsWithJoin(joined) && i < physical.size()) {
        joined.setLength(joined.length() - 1);
        joined.append(physical.get(i));
        i++;
      }
      if (endsWithJoin(joined)) {
        joined.setLength(joined.length() - 1);
      }
      logical.add(joined.toString());
    }
    return List.copyOf(logical);
  }

  /** Whether the buffer ends in an odd run of backslashes. */
  private static boolean endsWithJoin(CharSequence text) {
    int backslashes = 0;
    for (int k = text.length() - 1; k >= 0 && text.charAt(k) == '\\'; k--) {
      backslashes++;
    }
    return backslashes % 2 == 1;
  }

  /** Classifies one line: directives drive the stack, live lines expand. */
  static void gateLine(GatePass pass, String line) {
    if (!line.isEmpty() && line.charAt(0) == '#') {
      String[] word = directiveWordAfter(line.substring(1));
      if (CPP_DIRECTIVE_WORDS.contains(word[0])) {
        gateDirective(pass, line, word[0], word[1]);
      } else {
        gateContent(pass, line);
      }
    } else {
      gateContent(pass, line);
    }
  }

  /** Emits a content line when live, expanding object-like macros. */
  static void gateContent(GatePass pass, String line) {
    if (pass.live()) {
      pass.out.add(expandGateLine(pass.env.objects, line));
    }
  }

  /** Handles one known directive (see the Haskell Note for the policy). */
  static void gateDirective(GatePass pass, String line, String word, String expr) {
    switch (word) {
      case "define" -> {
        if (pass.live()) {
          String[] parsed = parseGateDefine(expr);
          if (parsed == null) {
            pass.out.add(line);
          } else if (parsed[1] == null) {
            pass.env.defineFunction(parsed[0]);
            pass.out.add(line);
          } else {
            pass.env.defineObject(parsed[0], parsed[1]);
            pass.out.add(line);
          }
        }
      }
      case "undef" -> {
        if (pass.live()) {
          String[] parsed = parseGateName(skipBlanks(expr));
          if (parsed != null) {
            pass.env.undefine(parsed[0]);
          }
        }
      }
      case "ifdef" -> {
        String[] parsed = parseGateName(skipBlanks(expr));
        pushGate(pass, parsed == null ? null : pass.env.isDefined(parsed[0]));
      }
      case "ifndef" -> {
        String[] parsed = parseGateName(skipBlanks(expr));
        pushGate(pass, parsed == null ? null : !pass.env.isDefined(parsed[0]));
      }
      case "if" -> pushGate(pass, evalGateIf(pass.env, expr));
      case "elif" -> elifGate(pass, expr);
      case "else" -> elseGate(pass);
      case "endif" -> {
        if (!pass.stack.isEmpty()) {
          pass.stack.pop();
        }
      }
      case "include", "import" -> {
        String name = parseGateInclude(expr);
        if (name != null && pass.live()) {
          pass.includes.add(name);
        }
      }
      default -> {
        // #line, #error, #warning and friends: dropped from the scan.
      }
    }
  }

  /** Pushes a conditional frame (undecidable stays live, untaken). */
  static void pushGate(GatePass pass, Boolean cond) {
    boolean outer = pass.live();
    boolean live = outer && Boolean.TRUE.equals(cond);
    boolean taken = Boolean.TRUE.equals(cond);
    pass.stack.push(new CondFrame(outer, taken, false, live));
  }

  /** An {@code #elif}: decided under a live, untaken, else-free frame. */
  static void elifGate(GatePass pass, String expr) {
    if (pass.stack.isEmpty()) {
      return;
    }
    CondFrame frame = pass.stack.pop();
    if (frame.sawElse() || !frame.outer()) {
      pass.stack.push(frame);
      return;
    }
    if (frame.taken()) {
      pass.stack.push(new CondFrame(frame.outer(), true, frame.sawElse(), false));
      return;
    }
    Boolean cond = evalGateIf(pass.env, expr);
    if (Boolean.TRUE.equals(cond)) {
      pass.stack.push(new CondFrame(frame.outer(), true, frame.sawElse(), frame.outer()));
    } else if (Boolean.FALSE.equals(cond)) {
      pass.stack.push(new CondFrame(frame.outer(), false, frame.sawElse(), false));
    } else {
      pass.stack.push(new CondFrame(frame.outer(), false, frame.sawElse(), frame.outer()));
    }
  }

  /** An {@code #else}: live exactly when the outer is live and untaken. */
  static void elseGate(GatePass pass) {
    if (pass.stack.isEmpty()) {
      return;
    }
    CondFrame frame = pass.stack.pop();
    if (frame.sawElse()) {
      pass.stack.push(frame);
      return;
    }
    pass.stack.push(new CondFrame(
        frame.outer(), true, true, frame.outer() && !frame.taken()));
  }

  /** Parses an include payload: {@code "..."} or {@code <...>}. */
  static String parseGateInclude(String expr) {
    String rest = skipBlanks(expr);
    if (rest.startsWith("\"")) {
      int end = rest.indexOf('"', 1);
      return end < 0 ? null : rest.substring(1, end);
    }
    if (rest.startsWith("<")) {
      int end = rest.indexOf('>', 1);
      return end < 0 ? null : rest.substring(1, end);
    }
    return null;
  }

  /**
   * Parses a {@code #define} payload: {@code [name, body]}, where a
   * null body marks a function-like name (defined, never expanded).
   * Null means malformed.
   */
  static String[] parseGateDefine(String expr) {
    String[] parsed = parseGateName(skipBlanks(expr));
    if (parsed == null) {
      return null;
    }
    String after = parsed[1];
    if (after.startsWith("(")) {
      return new String[] {parsed[0], null};
    }
    return new String[] {parsed[0], trimGate(skipBlanks(after))};
  }

  /**
   * Decides an {@code #if} expression: {@code 1} is live, {@code 0}
   * is dead, a bare object-like {@code 1}/{@code 0} name decides over
   * its body, {@code MIN_VERSION_<pkg>(a,b,c)} decides over the
   * threaded {@code VERSION_<pkg>} triple, and {@code defined}
   * queries decide over the environment. Null means undecidable (the
   * {@code #if} group stays inactive while {@code #else} and
   * undecidable {@code #elif} stay live). See Note [PureTH Slice 8
   * name hygiene and versioned CPP] in {@code
   * GhcJvm.Frontend.PureThSplice}.
   */
  static Boolean evalGateIf(CppDefineEnv env, String expr) {
    String rest = skipBlanks(expr);
    if (rest.equals("1")) {
      return Boolean.TRUE;
    }
    if (rest.equals("0")) {
      return Boolean.FALSE;
    }
    Boolean versioned = evalMinVersion(env, rest);
    if (versioned != null) {
      return versioned;
    }
    Boolean bare = evalBareIf(env, rest);
    if (bare != null) {
      return bare;
    }
    return evalGateDefined(env, rest);
  }

  /**
   * Decides a bare {@code #if NAME} over an object-like {@code
   * 1}/{@code 0} body, the way the oracle's own expansion reads it
   * (bare {@code -DNAME} flags define {@code 1}). A function-like
   * name, any other body, or trailing tokens after the name stay
   * undecidable (null).
   */
  static Boolean evalBareIf(CppDefineEnv env, String text) {
    String[] named = parseGateName(text);
    if (named == null || !skipBlanks(named[1]).isEmpty()) {
      return null;
    }
    String body = env.objects.get(named[0]);
    if (body == null) {
      return null;
    }
    String trimmed = trimGate(skipBlanks(body));
    if (trimmed.equals("1")) {
      return Boolean.TRUE;
    }
    if (trimmed.equals("0")) {
      return Boolean.FALSE;
    }
    return null;
  }

  /**
   * Decides a {@code MIN_VERSION_<pkg>(a,b,c)} query over the
   * threaded environment: the predicate name must be defined (the
   * Cabal-style header defines it function-like) and the
   * object-like {@code VERSION_<pkg>} body must parse as a dotted
   * triple. The wanted triple is live exactly when it does not
   * exceed the known version. Null means undecidable (live).
   */
  static Boolean evalMinVersion(CppDefineEnv env, String text) {
    String prefix = "MIN_VERSION_";
    if (!text.startsWith(prefix)) {
      return null;
    }
    String[] named = parseGateName(text.substring(prefix.length()));
    if (named == null) {
      return null;
    }
    String pkg = named[0];
    if (!env.isDefined("MIN_VERSION_" + pkg)) {
      return null;
    }
    String[] want = parseMinVersionArgs(named[1]);
    if (want == null) {
      return null;
    }
    String haveBody = env.objects.get("VERSION_" + pkg);
    String[] have = parseDottedTriple(haveBody);
    if (have == null) {
      return null;
    }
    for (int k = 0; k < 3; k++) {
      int cmp = compareNums(want[k], have[k]);
      if (cmp != 0) {
        return cmp < 0;
      }
    }
    return Boolean.TRUE;
  }

  /**
   * Parses {@code (a,b,c)} with blanks tolerated around numbers and
   * commas into normalized digit strings, or null. The {@code (}
   * must immediately open the predicate name and nothing but blanks
   * may follow the closing {@code )}, exactly as the oracle requires
   * of function-like invocations.
   */
  static String[] parseMinVersionArgs(String text) {
    if (!text.startsWith("(")) {
      return null;
    }
    String[] first = parseDecHead(skipBlanks(text.substring(1)));
    if (first == null || !skipBlanks(first[1]).startsWith(",")) {
      return null;
    }
    String[] second = parseDecHead(skipBlanks(skipBlanks(first[1]).substring(1)));
    if (second == null || !skipBlanks(second[1]).startsWith(",")) {
      return null;
    }
    String[] third = parseDecHead(skipBlanks(skipBlanks(second[1]).substring(1)));
    if (third == null || !skipBlanks(third[1]).startsWith(")")) {
      return null;
    }
    String tail = skipBlanks(third[1]).substring(1);
    if (!skipBlanks(tail).isEmpty()) {
      return null;
    }
    return new String[] {normNum(first[0]), normNum(second[0]), normNum(third[0])};
  }

  /**
   * Parses a non-negative decimal at the head: {@code [digits,
   * tail]}, or null when no digit opens the text. Never throws,
   * however long the digit run.
   */
  static String[] parseDecHead(String text) {
    int j = 0;
    while (j < text.length() && text.charAt(j) >= '0' && text.charAt(j) <= '9') {
      j++;
    }
    if (j == 0) {
      return null;
    }
    return new String[] {text.substring(0, j), text.substring(j)};
  }

  /** Strips leading zeros so digit strings compare numerically. */
  static String normNum(String digits) {
    int j = 0;
    while (j + 1 < digits.length() && digits.charAt(j) == '0') {
      j++;
    }
    return digits.substring(j);
  }

  /** Numeric order on normalized digit strings: shorter is smaller. */
  static int compareNums(String a, String b) {
    if (a.length() != b.length()) {
      return Integer.compare(a.length(), b.length());
    }
    return a.compareTo(b);
  }

  /**
   * Parses a dotted version triple (quoted or bare) into normalized
   * digit strings, or null. The first three numeric components
   * decide; trailing components (the patch level) are tolerated, and
   * any tail after the third component is ignored.
   */
  static String[] parseDottedTriple(String body) {
    if (body == null) {
      return null;
    }
    String text = stripGateQuotes(skipBlanks(body).strip());
    String[] first = parseDecHead(text);
    if (first == null || !first[1].startsWith(".")) {
      return null;
    }
    String[] second = parseDecHead(first[1].substring(1));
    if (second == null || !second[1].startsWith(".")) {
      return null;
    }
    String[] third = parseDecHead(second[1].substring(1));
    if (third == null) {
      return null;
    }
    return new String[] {normNum(first[0]), normNum(second[0]), normNum(third[0])};
  }

  /** Drops one pair of surrounding double quotes, if present. */
  static String stripGateQuotes(String text) {
    if (text.length() >= 2
        && text.charAt(0) == '"'
        && text.charAt(text.length() - 1) == '"') {
      return text.substring(1, text.length() - 1);
    }
    return text;
  }

  /** Decides a {@code defined} query; null when no query opens here. */
  static Boolean evalGateDefined(CppDefineEnv env, String rest) {
    if (!rest.startsWith("defined")) {
      return null;
    }
    String after = skipBlanks(rest.substring("defined".length()));
    if (after.startsWith("(")) {
      String[] parsed = parseGateName(skipBlanks(after.substring(1)));
      if (parsed == null || !skipBlanks(parsed[1]).startsWith(")")) {
        return null;
      }
      return env.isDefined(parsed[0]);
    }
    String[] parsed = parseGateName(after);
    return parsed == null ? null : env.isDefined(parsed[0]);
  }

  /** Parses a macro name at the head: {@code [name, rest]}, or null. */
  static String[] parseGateName(String text) {
    if (text.isEmpty() || !isGateNameStart(text.charAt(0))) {
      return null;
    }
    int j = 1;
    while (j < text.length() && isGateNameChar(text.charAt(j))) {
      j++;
    }
    return new String[] {text.substring(0, j), text.substring(j)};
  }

  /** Expands object-like macros on one line to a bounded fixpoint. */
  static String expandGateLine(Map<String, String> objects, String line) {
    String current = line;
    for (int n = 0; n < 64; n++) {
      String next = expandOnce(objects, current);
      if (next.equals(current)) {
        return current;
      }
      current = next;
    }
    return current;
  }

  /** One identifier-substitution sweep, literals shielded. */
  static String expandOnce(Map<String, String> objects, String line) {
    StringBuilder out = new StringBuilder(line.length() + 16);
    int i = 0;
    while (i < line.length()) {
      char c = line.charAt(i);
      if (c == '"') {
        String[] lit = takeGateString(line.substring(i));
        out.append(lit[0]);
        i += lit[0].length();
      } else if (c == '\'') {
        String lit = takeGateCharLit(line.substring(i));
        if (lit == null) {
          out.append('\'');
          i++;
        } else {
          out.append(lit);
          i += lit.length();
        }
      } else if (isGateIdentStart(c)) {
        int j = i + 1;
        while (j < line.length() && isGateIdentChar(line.charAt(j))) {
          j++;
        }
        String name = line.substring(i, j);
        String body = objects.get(name);
        out.append(body == null ? name : body);
        i = j;
      } else {
        out.append(c);
        i++;
      }
    }
    return out.toString();
  }

  /** Takes a {@code "..."} literal with escapes; runs to end of line. */
  static String[] takeGateString(String text) {
    StringBuilder lit = new StringBuilder("\"");
    int i = 1;
    while (i < text.length()) {
      char c = text.charAt(i);
      if (c == '\\' && i + 1 < text.length()) {
        lit.append(c).append(text.charAt(i + 1));
        i += 2;
      } else if (c == '"') {
        lit.append('"');
        return new String[] {lit.toString(), text.substring(i + 1)};
      } else {
        lit.append(c);
        i++;
      }
    }
    return new String[] {lit.toString(), ""};
  }

  /** Takes a {@code '..'} literal; null when no literal opens here. */
  static String takeGateCharLit(String text) {
    if (text.length() < 2 || text.charAt(0) != '\'') {
      return null;
    }
    StringBuilder lit = new StringBuilder("'");
    int i = 1;
    while (i < text.length()) {
      char c = text.charAt(i);
      if (c == '\\' && i + 1 < text.length()) {
        lit.append(c).append(text.charAt(i + 1));
        i += 2;
      } else if (c == '\'') {
        lit.append('\'');
        return lit.toString();
      } else {
        lit.append(c);
        i++;
      }
    }
    return null;
  }

  /**
   * {@code import} declarations of already gate-filtered text, in
   * source order. Comments are stripped first, so commented-out
   * imports name nothing.
   */
  public static List<String> importsOfText(String text) {
    Objects.requireNonNull(text, "text");
    List<String> modules = new ArrayList<>();
    for (String line : linesOf(text)) {
      String code = stripGateComment(line);
      String[] tokens = code.split("\\s+");
      List<String> words = new ArrayList<>();
      for (String token : tokens) {
        if (!token.isEmpty()) {
          words.add(token);
        }
      }
      if (words.isEmpty() || !words.get(0).equals("import")) {
        continue;
      }
      int k = 1;
      if (k < words.size() && words.get(k).equals("qualified")) {
        k++;
      }
      if (k < words.size() && words.get(k).equals("safe")) {
        k++;
      }
      if (k + 2 < words.size()
          && words.get(k).equals("{-#")
          && words.get(k + 1).equals("SOURCE")
          && words.get(k + 2).equals("#-")) {
        k += 3;
      }
      if (k < words.size() && isModuleName(words.get(k))) {
        modules.add(words.get(k));
      }
    }
    return List.copyOf(modules);
  }

  /**
   * {@code import}s of the source after file-local gate filtering.
   */
  public static List<String> importedModules(String source) {
    Objects.requireNonNull(source, "source");
    return importsOfText(expandCppForGate(new CppDefineEnv(), source));
  }

  /** Cuts a {@code --} line comment, respecting string literals. */
  static String stripGateComment(String line) {
    StringBuilder out = new StringBuilder(line.length());
    int i = 0;
    while (i < line.length()) {
      char c = line.charAt(i);
      if (c == '"') {
        String[] lit = takeGateString(line.substring(i));
        out.append(lit[0]);
        i += lit[0].length();
      } else if (c == '\'') {
        String lit = takeGateCharLit(line.substring(i));
        if (lit == null) {
          out.append('\'');
          i++;
        } else {
          out.append(lit);
          i += lit.length();
        }
      } else if (c == '-' && i + 1 < line.length() && line.charAt(i + 1) == '-') {
        break;
      } else {
        out.append(c);
        i++;
      }
    }
    return out.toString();
  }

  /** Whether a word is a Haskell module name (capitalised, dotted). */
  static boolean isModuleName(String word) {
    if (word.isEmpty()
        || word.charAt(0) < 'A'
        || word.charAt(0) > 'Z') {
      return false;
    }
    for (int i = 1; i < word.length(); i++) {
      char c = word.charAt(i);
      if (!isGateNameChar(c) && c != '.' && c != '\'') {
        return false;
      }
    }
    return true;
  }

  /** Splits text into lines, tolerating carriage returns. */
  static List<String> linesOf(String text) {
    List<String> lines = new ArrayList<>();
    int start = 0;
    for (int i = 0; i < text.length(); i++) {
      if (text.charAt(i) == '\n') {
        lines.add(stripCr(text.substring(start, i)));
        start = i + 1;
      }
    }
    if (start < text.length()) {
      lines.add(stripCr(text.substring(start)));
    } else if (text.endsWith("\n")) {
      lines.add("");
    }
    return lines;
  }

  /** Drops one trailing carriage return, if present. */
  private static String stripCr(String line) {
    return line.endsWith("\r") ? line.substring(0, line.length() - 1) : line;
  }

  /** Skips blanks (space, tab, newline, carriage return). */
  static String skipBlanks(String text) {
    int i = 0;
    while (i < text.length() && isBlank(text.charAt(i))) {
      i++;
    }
    return text.substring(i);
  }

  /** Trims blank edges. */
  static String trimGate(String text) {
    int end = text.length();
    while (end > 0 && isBlank(text.charAt(end - 1))) {
      end--;
    }
    return skipBlanks(text.substring(0, end));
  }

  /** Macro-name start characters: letters, {@code _}, {@code $}. */
  static boolean isGateNameStart(char c) {
    return (c >= 'a' && c <= 'z')
        || (c >= 'A' && c <= 'Z')
        || c == '_'
        || c == '$';
  }

  /** Macro-name continuation characters. */
  static boolean isGateNameChar(char c) {
    return isGateNameStart(c) || (c >= '0' && c <= '9');
  }

  /** Identifier start characters for expansion. */
  static boolean isGateIdentStart(char c) {
    return isGateNameStart(c);
  }

  /** Identifier continuation characters for expansion (tick included). */
  static boolean isGateIdentChar(char c) {
    return isGateNameChar(c) || c == '\'';
  }

  /**
   * Command-line defines as a gate environment: joined {@code -D}
   * spellings (bare, {@code =body}, or function-like) define, {@code
   * -U} undefines, later flags win. Mirrors the oracle's command
   * line; value-taking flags are skipped with their value.
   */
  static CppDefineEnv definedFromFlags(List<String> extraArgs) {
    CppDefineEnv env = new CppDefineEnv();
    for (int i = 0; i < extraArgs.size(); i++) {
      String arg = extraArgs.get(i);
      if (SourceDriver.FRONTEND_VALUE_FLAGS.contains(arg)) {
        i++;
      } else if (arg.startsWith("-D") && arg.length() > 2) {
        parseDefineFlag(arg.substring(2), env);
      } else if (arg.startsWith("-U") && arg.length() > 2) {
        env.undefine(arg.substring(2));
      }
    }
    return env;
  }

  /** Parses one joined {@code -D} payload into the environment. */
  static void parseDefineFlag(String payload, CppDefineEnv env) {
    String[] parsed = parseGateName(payload);
    if (parsed == null) {
      return;
    }
    String after = parsed[1];
    if (after.startsWith("(")) {
      env.defineFunction(parsed[0]);
    } else if (after.startsWith("=")) {
      env.defineObject(parsed[0], after.substring(1));
    } else if (after.isEmpty()) {
      env.defineObject(parsed[0], "1");
    }
  }

  /**
   * Include dirs from joined {@code -I} spellings, resolved against
   * the invocation directory. A bare {@code -I} rides verbatim to the
   * frontend (never consumed), exactly like GHC.
   */
  static List<Path> includeDirsFromFlags(List<String> extraArgs, Path invocationCwd) {
    List<Path> dirs = new ArrayList<>();
    for (int i = 0; i < extraArgs.size(); i++) {
      String arg = extraArgs.get(i);
      if (SourceDriver.FRONTEND_VALUE_FLAGS.contains(arg)) {
        i++;
      } else if (arg.startsWith("-I") && arg.length() > 2) {
        dirs.add(invocationCwd.resolve(arg.substring(2)));
      }
    }
    return List.copyOf(dirs);
  }

  /**
   * Import dirs from joined {@code -i} spellings, resolved against
   * the invocation directory. Exact-value flags (such as {@code
   * -ignore-package}) are skipped with their value first.
   */
  static List<Path> importDirsFromFlags(List<String> extraArgs, Path invocationCwd) {
    List<Path> dirs = new ArrayList<>();
    for (int i = 0; i < extraArgs.size(); i++) {
      String arg = extraArgs.get(i);
      if (SourceDriver.FRONTEND_VALUE_FLAGS.contains(arg)) {
        i++;
      } else if (arg.startsWith("-i") && arg.length() > 2) {
        dirs.add(invocationCwd.resolve(arg.substring(2)));
      }
    }
    return List.copyOf(dirs);
  }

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
   * Whether a {@code qAddDependentFile} path stays inside the
   * hermetic sandbox: a non-empty relative path with no
   * parent-directory segments and no NUL bytes. Absolute paths,
   * drive-qualified paths, {@code ..} escapes, and the empty path
   * fail closed. See Note [PureTH Slice 6 quasiquote directions and
   * header defines] in {@code
   * GhcJvm.Frontend.PureThSplice}.
   */
  static boolean isSandboxedDepPath(String path) {
    Objects.requireNonNull(path, "path");
    if (path.isEmpty() || path.indexOf('\0') >= 0) {
      return false;
    }
    char first = path.charAt(0);
    if (first == '/' || first == '\\') {
      return false;
    }
    if (path.length() >= 2 && path.charAt(1) == ':' && isDriveLetter(path.charAt(0))) {
      return false;
    }
    for (String segment : path.split("[/\\\\]", -1)) {
      if (segment.equals("..")) {
        return false;
      }
    }
    return true;
  }

  /** Drive letters for the uniform cross-platform sandbox rule. */
  private static boolean isDriveLetter(char c) {
    return (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z');
  }

  /**
   * Blanks sandboxed {@code qAddDependentFile "path"} occurrences
   * (with spaces, preserving length so neighbors cannot fuse).
   * Anything else -- a non-literal argument, an out-of-sandbox path,
   * or a bare mention -- stays visible and fails closed through the
   * banned table. See Note [PureTH Slice 6 quasiquote directions and
   * header defines] in {@code
   * GhcJvm.Frontend.PureThSplice}.
   */
  static String stripSandboxedDeps(String source) {
    Objects.requireNonNull(source, "source");
    String token = "qAddDependentFile";
    StringBuilder out = new StringBuilder(source.length());
    int i = 0;
    while (i < source.length()) {
      if (source.startsWith(token, i) && boundaryBefore(source, i)
          && boundaryAfter(source, i + token.length())) {
        int end = blankedEnd(source, i + token.length());
        if (end >= 0) {
          for (int k = i; k < end; k++) {
            out.append(' ');
          }
          i = end;
          continue;
        }
      }
      out.append(source.charAt(i));
      i++;
    }
    return out.toString();
  }

  /** Token boundary before an occurrence: start or a non-token char. */
  private static boolean boundaryBefore(String source, int at) {
    return at == 0 || !isTokenChar(source.charAt(at - 1));
  }

  /** Token boundary after an occurrence: end or a non-token char. */
  private static boolean boundaryAfter(String source, int end) {
    return end >= source.length() || !isTokenChar(source.charAt(end));
  }

  /**
   * End offset (exclusive) of a sandboxed dependency registration
   * opening at {@code open}, or {@code -1} when no sandboxed string
   * literal follows.
   */
  private static int blankedEnd(String source, int open) {
    int k = open;
    while (k < source.length() && isBlank(source.charAt(k))) {
      k++;
    }
    if (k >= source.length() || source.charAt(k) != '"') {
      return -1;
    }
    StringBuilder body = new StringBuilder();
    int p = k + 1;
    while (p < source.length()) {
      char c = source.charAt(p);
      if (c == '\\' && p + 1 < source.length()) {
        body.append(source, p, p + 2);
        p += 2;
      } else if (c == '"') {
        return isSandboxedDepPath(body.toString()) ? p + 1 : -1;
      } else {
        body.append(c);
        p++;
      }
    }
    return -1;
  }

  /**
   * The first impurity finding in deterministic scan order, if any:
   * banned tokens first, then unknown quasi-quoters, then ill-scoped
   * splice shapes (See Note [PureTH Slice 3 splice shapes] in {@code
   * GhcJvm.Frontend.PureThSplice}). Empty means the source is clean
   * for hermetic splice expansion.
   *
   * <p>Slice 5 classifies the gate text (see {@link
   * #expandCppForGate}) when the source carries column-zero
   * directives and the raw source otherwise, so directive-free
   * verdicts stay byte-identical. See Note [PureTH Slice 5 CPP and
   * multi-module shapes] in {@code
   * GhcJvm.Frontend.PureThSplice}.
   *
   * <p>Slice 6 blanks sandboxed dependency registrations first (see
   * {@link #stripSandboxedDeps}), so only out-of-sandbox or
   * non-literal dependency edges reach the banned table. See Note
   * [PureTH Slice 6 quasiquote directions and header defines] in
   * {@code GhcJvm.Frontend.PureThSplice}.
   */
  public static Optional<ImpurityHit> findImpurity(String source) {
    Objects.requireNonNull(source, "source");
    return findImpurityWithDefines(new CppDefineEnv(), source);
  }

  /**
   * {@link #findImpurity} over caller-supplied command-line defines
   * ({@code -DNAME}, {@code -DNAME=body}): predefined names decide
   * {@code #ifdef} / {@code #ifndef} exactly as the oracle's command
   * line does. An empty environment is the file-local reading.
   */
  public static Optional<ImpurityHit> findImpurityWithDefines(
      CppDefineEnv predefined, String source) {
    Objects.requireNonNull(predefined, "predefined");
    Objects.requireNonNull(source, "source");
    // Always expanded under the environment: the oracle applies
    // predefined and header macros to every file, whether or not the
    // file itself carries directives. With an empty environment this
    // agrees with the Slice 5 file-local reading verdict-for-verdict.
    // See Note [PureTH Slice 6 quasiquote directions and header
    // defines] in {@code GhcJvm.Frontend.PureThSplice}.
    String gate = stripSandboxedDeps(expandCppForGate(predefined, source));
    for (BannedToken banned : BANNED_TOKENS) {
      if (tokenHit(banned.token(), gate)) {
        return Optional.of(
            new ImpurityHit(banned.category(), banned.token(), banned.remediation()));
      }
    }
    String quoter = findQuasiQuoter(gate);
    if (quoter != null && !BLESSED_QUOTERS.contains(quoter)) {
      return Optional.of(new ImpurityHit("CatRunIO", "quasiquoter " + quoter,
          "unknown quasi-quoters may run arbitrary IO at compile time;"
              + " use one of sql, regex, uri, fmt"));
    }
    return findIllScoped(gate);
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
   * pass; impure sources fail closed with an attributed refusal. The
   * pass-through value is unaffected: only the verdict is computed.
   */
  public static Optional<HookRefusal> evaluateSource(String moduleName, String source) {
    Objects.requireNonNull(moduleName, "moduleName");
    Objects.requireNonNull(source, "source");
    return evaluateSourceWithEnv(moduleName, source, new CppDefineEnv(), "");
  }

  /**
   * {@link #evaluateSource} over caller-supplied command-line defines
   * (joined {@code -D} spellings): {@code #ifdef} / {@code #ifndef}
   * decide exactly as the oracle's command line does.
   */
  public static Optional<HookRefusal> evaluateSourceWithFlags(
      String moduleName, String source, List<String> extraArgs) {
    Objects.requireNonNull(moduleName, "moduleName");
    Objects.requireNonNull(source, "source");
    Objects.requireNonNull(extraArgs, "extraArgs");
    return evaluateSourceWithEnv(moduleName, source, definedFromFlags(extraArgs), "");
  }

  /** Classifies one source text with an explicit define environment. */
  static Optional<HookRefusal> evaluateSourceWithEnv(
      String moduleName, String source, CppDefineEnv predefined, String via) {
    if (!hasSpliceMarkers(source)) {
      return Optional.empty();
    }
    Optional<ImpurityHit> hit = findImpurityWithDefines(predefined, source);
    if (hit.isEmpty()) {
      return Optional.empty();
    }
    ImpurityHit found = hit.get();
    return Optional.of(new HookRefusal("beforeFrontend",
        "pureth: module " + moduleName + " refused [" + found.category() + "] "
            + found.symbol() + " -- " + found.remediation() + via + " (no iserv)"));
  }

  /**
   * Pre-frontend gate: classifies the request source plus the sibling
   * sources the oracle compiles with it (same-directory
   * {@code import}s and quote-/angle-{@code #include}s, transitively
   * to a bound), and fails closed on impure splices before resource
   * discovery. Every classified file is judged under its
   * header-threaded environment, so a macro-fed splice sees the same
   * defines the oracle parses. An unreadable source passes: the
   * frontend owns the genuine missing-file diagnostic and this gate
   * must not mask it. See Note [PureTH Slice 5 CPP and multi-module
   * shapes] and Note [PureTH Slice 6 quasiquote directions and
   * header defines] in {@code
   * GhcJvm.Frontend.PureThSplice}.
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
    String topModule = moduleNameOf(context.request().sourceSpelling());
    List<String> extraArgs = context.request().extraFrontendArgs();
    CppDefineEnv predefined = definedFromFlags(extraArgs);
    Optional<HookRefusal> top =
        evaluateSourceWithEnv(topModule, text, predefined, "");
    if (top.isPresent()) {
      return top;
    }
    // Slice 6: thread header defines into the top unit before the
    // sibling walk, so a macro-fed splice is judged by what the
    // oracle parses (see the Slice 6 Note in
    // GhcJvm.Frontend.PureThSplice). A pure header changes nothing;
    // an impure one refuses here with direct attribution.
    Path topParent = source.toAbsolutePath().normalize().getParent();
    List<Path> topIncludeDirs = new ArrayList<>();
    if (topParent != null) {
      topIncludeDirs.add(topParent);
    }
    topIncludeDirs.addAll(
        includeDirsFromFlags(extraArgs, context.request().invocationCwd()));
    Optional<HookRefusal> threadedTop = evaluateFileWithHeaders(
        topModule, source, text, predefined, topIncludeDirs, "");
    if (threadedTop.isPresent()) {
      return threadedTop;
    }
    return checkSiblingSources(context, source, text, predefined, topModule);
  }

  /** One sibling worklist entry: the file, its attribution, and depth. */
  private record Sibling(Path path, String label, int depth) {}

  /**
   * Follows same-directory imports and include-dir includes from the
   * top source (transitively, visited, bounded): the oracle compiles
   * every one of them, so each is classified with the same
   * flags-aware verdict. Unreadable siblings pass (the frontend owns
   * the diagnostic); the first impurity refuses with a {@code via}
   * attribution naming the top module.
   */
  static Optional<HookRefusal> checkSiblingSources(
      FrontendStageContext context,
      Path topPath,
      String topText,
      CppDefineEnv predefined,
      String topModule) {
    Path parent = topPath.toAbsolutePath().normalize().getParent();
    if (parent == null) {
      return Optional.empty();
    }
    List<String> extraArgs = context.request().extraFrontendArgs();
    Path cwd = context.request().invocationCwd();
    List<Path> importDirs = new ArrayList<>();
    importDirs.add(parent);
    importDirs.addAll(importDirsFromFlags(extraArgs, cwd));
    List<Path> includeDirs = new ArrayList<>();
    includeDirs.add(parent);
    includeDirs.addAll(includeDirsFromFlags(extraArgs, cwd));
    Set<Path> visited = new LinkedHashSet<>();
    visited.add(topPath.toAbsolutePath().normalize());
    Deque<Sibling> work = new ArrayDeque<>();
    enqueueSiblings(work, visited, importDirs, includeDirs, topText, predefined, 0);
    int classified = 0;
    while (!work.isEmpty() && classified < MAX_SIBLING_FILES) {
      Sibling next = work.removeFirst();
      classified++;
      String depText;
      try {
        depText = Files.readString(next.path(), StandardCharsets.UTF_8);
      } catch (IOException | RuntimeException e) {
        continue;
      }
      // Slice 6: each sibling is classified under its own
      // header-threaded environment, exactly like the top unit (see
      // the Slice 6 Note in GhcJvm.Frontend.PureThSplice).
      Optional<HookRefusal> refused = evaluateFileWithHeaders(
          next.label(), next.path(), depText, predefined, includeDirs,
          " (via " + topModule + ")");
      if (refused.isPresent()) {
        return refused;
      }
      if (next.depth() < 8) {
        enqueueSiblings(
            work, visited, importDirs, includeDirs, depText, predefined, next.depth() + 1);
      }
    }
    return Optional.empty();
  }

  /** Enqueues a source's resolvable imports and includes, in order. */
  static void enqueueSiblings(
      Deque<Sibling> work,
      Set<Path> visited,
      List<Path> importDirs,
      List<Path> includeDirs,
      String text,
      CppDefineEnv predefined,
      int depth) {
    CppDefineEnv fileEnv = predefined.copy();
    String gate = hasCppDirectives(text) ? expandCppForGate(fileEnv, text) : text;
    for (String module : importsOfText(gate)) {
      String rel = module.replace('.', '/');
      boolean resolved = false;
      for (Path dir : importDirs) {
        if (resolved) {
          break;
        }
        for (String ext : List.of(".hs", ".lhs")) {
          Path candidate = dir.resolve(rel + ext).toAbsolutePath().normalize();
          if (!visited.add(candidate)) {
            resolved = true;
            break;
          }
          if (Files.isRegularFile(candidate)) {
            work.addLast(new Sibling(candidate, module, depth));
            resolved = true;
            break;
          }
        }
      }
    }
    CppDefineEnv includeEnv = predefined.copy();
    for (String include : activeIncludes(includeEnv, text)) {
      for (Path dir : includeDirs) {
        Path candidate = dir.resolve(include).toAbsolutePath().normalize();
        if (!visited.add(candidate)) {
          break;
        }
        if (Files.isRegularFile(candidate)) {
          work.addLast(new Sibling(candidate, moduleNameOf(include), depth));
          break;
        }
      }
    }
  }

  /**
   * The defines one header contributes under the includer's
   * environment: the accumulated environment after the gate pass,
   * which already folds the header's own {@code #define} /
   * {@code #undef} and conditional decisions over the incoming
   * defines. See Note [PureTH Slice 6 quasiquote directions and
   * header defines] in {@code
   * GhcJvm.Frontend.PureThSplice}.
   */
  static CppDefineEnv headerDefinesOf(CppDefineEnv predefined, String headerText) {
    Objects.requireNonNull(predefined, "predefined");
    Objects.requireNonNull(headerText, "headerText");
    return runGatePass(predefined.copy(), headerText).env;
  }

  /**
   * Threads transitively included header defines (depth-first, source
   * order, bounded) into the includer's environment, starting from
   * the command-line predefined defines. Each file's active includes
   * are enumerated once under the environment threaded from the
   * headers that precede it; unreadable headers pass (the frontend
   * owns the genuine missing-file diagnostic). Deterministic for
   * fixed build inputs; bounded by {@link #MAX_THREADED_HEADERS}
   * files and {@link #MAX_THREAD_DEPTH} nesting. See Note [PureTH
   * Slice 6 quasiquote directions and header defines] in {@code
   * GhcJvm.Frontend.PureThSplice}.
   */
  static CppDefineEnv threadHeaderDefines(
      CppDefineEnv predefined,
      Path parent,
      String topText,
      List<Path> includeDirs) {
    Objects.requireNonNull(predefined, "predefined");
    Objects.requireNonNull(parent, "parent");
    Objects.requireNonNull(topText, "topText");
    Objects.requireNonNull(includeDirs, "includeDirs");
    CppDefineEnv threaded = predefined.copy();
    Set<Path> visited = new LinkedHashSet<>();
    int[] budget = {MAX_THREADED_HEADERS};
    threadHeadersInto(threaded, parent, topText, includeDirs, visited, 0, budget);
    return threaded;
  }

  /** Folds one file's active includes into the threaded environment. */
  private static void threadHeadersInto(
      CppDefineEnv threaded,
      Path parent,
      String text,
      List<Path> includeDirs,
      Set<Path> visited,
      int depth,
      int[] budget) {
    if (depth > MAX_THREAD_DEPTH || budget[0] <= 0) {
      return;
    }
    GatePass probe = runGatePass(threaded.copy(), text);
    for (String include : probe.includes) {
      if (budget[0] <= 0) {
        return;
      }
      Path candidate = resolveInclude(includeDirs, include);
      if (candidate == null || !visited.add(candidate)) {
        continue;
      }
      String headerText;
      try {
        headerText = Files.readString(candidate, StandardCharsets.UTF_8);
      } catch (IOException | RuntimeException e) {
        continue;
      }
      budget[0]--;
      GatePass header = runGatePass(threaded.copy(), headerText);
      replaceEnv(threaded, header.env);
      Path headerParent = candidate.toAbsolutePath().normalize().getParent();
      threadHeadersInto(threaded, headerParent == null ? parent : headerParent,
          headerText, includeDirs, visited, depth + 1, budget);
    }
  }

  /** Replaces the threaded environment with the header pass result. */
  private static void replaceEnv(CppDefineEnv threaded, CppDefineEnv folded) {
    threaded.objects.clear();
    threaded.objects.putAll(folded.objects);
    threaded.functionLike.clear();
    threaded.functionLike.addAll(folded.functionLike);
    for (String name : folded.order) {
      if (!threaded.order.contains(name)) {
        threaded.order.add(name);
      }
    }
  }

  /** Resolves an include against the include dirs, in order. */
  private static Path resolveInclude(List<Path> includeDirs, String include) {
    for (Path dir : includeDirs) {
      Path candidate = dir.resolve(include).toAbsolutePath().normalize();
      if (Files.isRegularFile(candidate)) {
        return candidate;
      }
    }
    return null;
  }

  /**
   * Classifies one file's text under its header-threaded environment:
   * the same verdict the including compilation unit carries, with
   * the caller's attribution. Unreadable state is impossible here
   * (the text is already in hand); only the verdict is computed.
   */
  static Optional<HookRefusal> evaluateFileWithHeaders(
      String label,
      Path file,
      String text,
      CppDefineEnv predefined,
      List<Path> includeDirs,
      String via) {
    Objects.requireNonNull(label, "label");
    Objects.requireNonNull(file, "file");
    Objects.requireNonNull(text, "text");
    Objects.requireNonNull(predefined, "predefined");
    Objects.requireNonNull(includeDirs, "includeDirs");
    Objects.requireNonNull(via, "via");
    Path parent = file.toAbsolutePath().normalize().getParent();
    CppDefineEnv threaded =
        parent == null
            ? predefined.copy()
            : threadHeaderDefines(predefined, parent, text, includeDirs);
    return evaluateSourceWithEnv(label, text, threaded, via);
  }

  /**
   * The deterministic multi-unit splice cache key: the owning module
   * name, the sorted define environment ({@code -D} flags plus
   * threaded header defines), and the gate text, separated by NUL
   * characters with trailing newlines stripped. The same triple
   * always renders the same key; different modules never share one;
   * define order never matters. See Note [PureTH Slice 7 typed
   * chains, fixity, and unit keys] in {@code
   * GhcJvm.Frontend.PureThSplice}.
   */
  public static String unitCacheKey(
      String moduleName, CppDefineEnv predefined, String source) {
    Objects.requireNonNull(moduleName, "moduleName");
    Objects.requireNonNull(predefined, "predefined");
    Objects.requireNonNull(source, "source");
    List<String> names = new ArrayList<>(predefined.objects.keySet());
    names.addAll(predefined.functionLike);
    names.sort(String::compareTo);
    StringBuilder defines = new StringBuilder();
    for (String name : new LinkedHashSet<>(names)) {
      if (predefined.objects.containsKey(name)) {
        defines.append(name).append('=').append(predefined.objects.get(name)).append(';');
      } else {
        defines.append(name).append("=<fn>;");
      }
    }
    String gate = stripKeyNewlines(expandCppForGate(predefined, source));
    return moduleName + '\0' + defines.toString() + '\0' + gate;
  }

  /** Strips trailing newlines so editor conventions never split the cache. */
  static String stripKeyNewlines(String text) {
    int end = text.length();
    while (end > 0 && text.charAt(end - 1) == '\n') {
      end--;
    }
    return text.substring(0, end);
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

  /**
   * Fixity queries covered by Slice 7, for the check harness. The
   * returned list is a copy; mutating it never affects the gate.
   */
  static List<String> pureFixityQueriesForCheck() {
    return List.copyOf(PURE_FIXITY_QUERIES);
  }

  /**
   * Name-hygiene queries covered by Slice 8, for the check harness.
   * The returned list is a copy; mutating it never affects the gate.
   */
  static List<String> pureNameQueriesForCheck() {
    return List.copyOf(PURE_NAME_QUERIES);
  }

  /**
   * Quasiquote directions covered by Slice 6, for the check harness.
   * The returned list is a copy; mutating it never affects the gate.
   */
  static List<String> pureQuasiDirectionsForCheck() {
    return List.copyOf(PURE_QUASI_DIRECTIONS);
  }

  /**
   * Top-level declaration vocabulary covered by Slice 6, for the
   * check harness. The returned list is a copy; mutating it never
   * affects the gate.
   */
  static List<String> pureTopDeclsForCheck() {
    return List.copyOf(PURE_TOP_DECLS);
  }

  /**
   * Directive words covered by Slice 5, for the check harness. The
   * returned list is a copy; mutating it never affects the gate.
   */
  static List<String> cppDirectiveWordsForCheck() {
    return List.copyOf(CPP_DIRECTIVE_WORDS);
  }
}
