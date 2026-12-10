// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.driver;

import ghcjvm.compiler.SourceDriver;
import java.io.File;
import java.io.IOException;
import java.math.BigInteger;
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
 * <p>Slice 9 carries function-like macros, compound conditionals, and
 * staged cross-module reification: {@code #define F(x, y)} calls
 * expand with argument substitution in live content lines and inside
 * {@code #if}/{@code #elif} expressions (malformed calls stay
 * verbatim, so a bad call can never hide an effect), {@code #if} /
 * {@code #elif} decide compound expressions over known macros
 * ({@code !}, {@code &&}, {@code ||}, comparisons, and arithmetic;
 * unknown names stay undecided exactly as before), and {@link
 * #pureChainQueriesForCheck} names the {@code Quote} / {@code Code} /
 * {@code reifyModule} vocabulary staged splices reify across
 * dependent local modules with. See Note [PureTH Slice 9
 * function-like CPP, elif chains, and staged reification] in {@code
 * GhcJvm.Frontend.PureThSplice}.
 *
 * <p>Slice 10 carries {@code #error} / {@code #warning} diagnostics,
 * variadic macros, and deterministic Template Haskell AST quotation
 * shapes: an active {@code #error} fails closed under {@code
 * CatCppError} while a {@code #error} / {@code #warning} inside a
 * skipped branch stays inert, {@code #define F(fmt, ...)} calls
 * expand with the trailing arguments joined verbatim into {@code
 * __VA_ARGS__}, and {@link #pureQuoteReifyForCheck} names the {@code
 * AppTypeE} / constructor / record / {@code Lift} quotation
 * vocabulary. See Note [PureTH Slice 10 error diagnostics, variadic
 * macros, and quoted AST shapes] in {@code
 * GhcJvm.Frontend.PureThSplice}.
 *
 * <p>Slice 11 carries comment-aware scanning, real token pasting,
 * typed quotation names, and macro-bomb budgets: directives and
 * impurity tokens inside Haskell nested block comments, line
 * comments, string/character literals, and named quasi-quote bodies
 * never count, {@code ##} pastes real tokens while the GNU comma
 * extension stays verbatim and a dangling {@code ##} fails closed
 * under {@code CatCppError}, {@code #param} stringifies, {@link
 * #pureTypedQueriesForCheck} names the pure typed-quotation
 * vocabulary, and a deterministic depth plus byte budget fails macro
 * bombs closed instead of hanging the build. See Note [PureTH Slice
 * 11 comment-aware CPP, token pasting, and expansion budgets] in
 * {@code GhcJvm.Frontend.PureThSplice}.
 *
 * <p>Slice 12 carries the cached {@code #include} dependency DAG,
 * full ANSI {@code #__VA_ARGS__} stringification with the GNU
 * comma-swallow extension, and the pure {@code qReify} descriptor
 * whitelist: quote-include names normalize lexically and order into
 * a deterministic dependency list that reports a missing edge or a
 * cycle instead of silently compiling past it (the driver resolves
 * the same normalized names across the relative directory and {@code
 * -I} search dirs and fails closed under {@code CatCppError} on a
 * missing or cyclic quote-include, while angle includes keep
 * deferring to the frontend); the unit cache key folds the transitive
 * {@code #include} content hashes (FNV-1a) into the key so a header
 * edit always splits the cache; a variadic body substitutes,
 * stringifies, and comma-swallows exactly as the {@code clang -E}
 * oracle renders it; and {@link #pureReifyQueriesForCheck} names the
 * pure reification descriptors. See Note [PureTH Slice 12 include
 * DAGs, VA-ANSI rendering, and reify descriptors] in {@code
 * GhcJvm.Frontend.PureThSplice}.
 *
 * <p>Slice 13 completes {@code #if} / {@code #elif} integer literals
 * and expressions, names the declaration-splice vocabulary, and
 * covers the {@code addDependentFile} alias: {@code 0x} / {@code 0b}
 * / {@code 0}-prefixed and suffixed ({@code U} / {@code L})
 * literals decide by value exactly as the clang-backed oracle values
 * them; {@code &&} with a zero left side and {@code ||} with a
 * nonzero left side decide without evaluating the right side;
 * division or remainder by zero on an evaluated path fails closed
 * under {@code CatCppError}; {@code [d| ... |]} bodies splice pure
 * declaration groups while {@code qNewName} / {@code newName}
 * freshen binders ({@link #pureDeclSplicesForCheck}); and {@code
 * addDependentFile} joins the banned table and the sandbox blanker.
 * See Note [PureTH Slice 13 radix literals, short-circuit, and decl
 * splices] in {@code GhcJvm.Frontend.PureThSplice}.
 *
 * <p>Slice 14 carries {@code #param} stringification, POSIX/ISO C99
 * blue-paint self-referential macro hiding, and pure pattern splices
 * with pure {@code Lift} dictionaries: a lone {@code #param} (or
 * {@code #__VA_ARGS__}) renders the normalized oracle spelling
 * (blank edges stripped, interior blank runs collapsed to one
 * space, {@code \} and {@code "} escaped); a sweep that reproduces
 * an earlier line state returns it instead of looping, so {@code
 * #define F(x) F(x)} calls and mutually recursive {@code #define A
 * B} / {@code #define B A} uses expand finitely -- byte-identical
 * to the {@code clang -E} oracle -- without consuming {@link
 * #MAX_CPP_EXPAND_DEPTH} or {@link #MAX_CPP_EXPAND_BYTES}, while
 * genuine fan-out ({@code #define BOMB BOMB BOMB}) never repeats a
 * state and keeps the Slice 11 budget refusal; closed {@code [p|
 * ... |]} pattern quotes pass once their payload is pure ({@link
 * #hasPatSplice}, {@link #purePatSplicesForCheck}, {@link
 * #pureLiftDictsForCheck}) while {@code runIO}, {@code qRunIO},
 * {@code unsafePerformIO}, {@code qAddForeignFile*}, {@code
 * qAddModFinalizer}, and {@code ..} dependency escapes keep their
 * fail-closed refusals. See Note [PureTH Slice 14 stringification,
 * blue paint, and pattern splices] in {@code
 * GhcJvm.Frontend.PureThSplice}.
 *
 * <p>Slice 15 resolves GHC/RTS system headers (the {@code
 * MachDeps.h} shape in T10245, cgrun071..080, T12136, cas_int) the
 * way the oracle does: quote-includes search the includer directory
 * and user {@code -I} dirs first, then the configured GHC include
 * dirs (explicit include dir, libdir, or the {@code ghc} on PATH --
 * never a subprocess, so the resident worker resolves identically),
 * and a known GHC system header that still cannot be located defers
 * to the frontend like an angle include instead of failing closed.
 * See Note [PureTH MachDeps GHC header resolution].
 *
 * <p>w274: C system headers resolved that way ({@code MachDeps.h},
 * {@code ghcautoconf.h}, {@code HsFFI.h}, {@code Rts.h}, any header
 * under the GHC include dirs) are judged for
 * CPP hygiene only -- a C comment word such as {@code socket} or a
 * {@code #define HAVE_SYS_SOCKET_H} line never reaches the Haskell
 * banned-token table, while header defines still thread into the
 * includer. See Note [PureTH system C header CPP hygiene (w274)].
 *
 * <p>w272-s1b: bare column-zero declaration splices (the {@code
 * T24081} {@code Main.hs} shape: {@code x}, {@code y}, {@code gen}
 * on their own lines, no {@code $(} marker) count as executable
 * splices on the CPP-expanded masked gate text, and siblings of a
 * bare-splice top are scanned raw because their Q-actions execute
 * in the top unit. Runtime-only quotation units
 * ({@code TH_overloaded_csp}) stay admitted.
 *
 * <p>See Note [Frontend PhaseHooks Seam] in PhaseHooks.
 *
 * <p>See Note [DriverPhaseHooks Composition Order] in
 * {@link DriverPhaseHooks}.
 *
 * <p>Note [PureTH default-on fast-fail wiring]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * The gate is default-on in every in-JVM lane: {@link
 * DriverPipeline#run(SourceDriver.Request)} chains {@link #hooks()}
 * first, so the resident worker ({@code ResidentSourceWorker}) and
 * the {@code SourceDriver} CLI refuse impure entry and sibling
 * sources before resource discovery (no toolchain spawn, no
 * artifact, exit 3 with attribution). Pure sources pass every hook
 * gate untouched, so their pipeline stays byte-identical. The
 * differential fallback stays available on every lane: {@code
 * -fno-pureth} (last flag wins) or {@code GHC_JVM_PURETH=0} (like
 * {@code scripts/ghc_jvm.py}) disables this gate; an unrecognized
 * non-empty {@code GHC_JVM_PURETH} value fails closed with an
 * attributed refusal instead of a silent default. The driver-level
 * {@code -fpureth} / {@code -fno-pureth} spellings never reach GHC:
 * {@code SourceCompile#frontendArgv} strips them, mirroring the
 * Python driver's consume-never-forward rule.
 */
public final class PureThPhaseHook implements DriverPhaseHooks {
  /** The shared instance: the hook carries no per-build state. */
  private static final PureThPhaseHook INSTANCE = new PureThPhaseHook();

  /** Driver-level opt-in spelling (consumed, never forwarded to GHC). */
  static final String PURETH_OPT_IN = "-fpureth";

  /** Driver-level opt-out spelling (consumed, never forwarded to GHC). */
  static final String PURETH_OPT_OUT = "-fno-pureth";

  /** Environment kill switch, mirrored from {@code scripts/ghc_jvm.py}. */
  static final String PURETH_ENV_VAR = "GHC_JVM_PURETH";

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
   * Whether the default-on gate applies to this request. A CLI flag
   * always wins (last {@code -fpureth} / {@code -fno-pureth} in the
   * request's extra frontend args); otherwise {@code GHC_JVM_PURETH}
   * {@code 0/false/no/off} disables and {@code 1/true/yes/on} (or
   * unset/empty) enables, exactly like {@code scripts/ghc_jvm.py}.
   * An unrecognized non-empty value yields empty: the caller fails
   * closed with an attributed refusal instead of a silent default.
   * See Note [PureTH default-on fast-fail wiring].
   */
  static Optional<Boolean> purethDecision(List<String> extraArgs) {
    Objects.requireNonNull(extraArgs, "extraArgs");
    String cli = null;
    for (String arg : extraArgs) {
      if (PURETH_OPT_OUT.equals(arg)) {
        cli = "off";
      } else if (PURETH_OPT_IN.equals(arg)) {
        cli = "on";
      }
    }
    if ("off".equals(cli)) {
      return Optional.of(false);
    }
    if ("on".equals(cli)) {
      return Optional.of(true);
    }
    String raw = System.getenv(PURETH_ENV_VAR);
    if (raw == null) {
      return Optional.of(true);
    }
    String norm = raw.strip().toLowerCase(java.util.Locale.ROOT);
    if (norm.isEmpty()
        || norm.equals("1")
        || norm.equals("true")
        || norm.equals("yes")
        || norm.equals("on")) {
      return Optional.of(true);
    }
    if (norm.equals("0")
        || norm.equals("false")
        || norm.equals("no")
        || norm.equals("off")) {
      return Optional.of(false);
    }
    return Optional.empty();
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
      new BannedToken("CatFileIO", "addDependentFile",
          "file dependencies require filesystem access; inline the content instead"),
      new BannedToken("CatFileIO", "qAddTempFile",
          "temporary files require filesystem access; compute the content purely"),
      new BannedToken("CatFileIO", "qAddForeignFile",
          "foreign file entries require filesystem access; link the object outside the splice"),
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
   * Multi-stage vocabulary covered by Slice 9 (See Note [PureTH Slice
   * 9 function-like CPP, elif chains, and staged reification] in
   * {@code GhcJvm.Frontend.PureThSplice}): the staged quote/splice
   * and module-reification names upstream packages chain across
   * dependent local modules with. Naming one alongside a splice
   * marker stays pure; only a banned token refuses. Older vocabulary
   * lists are untouched: earlier slices pin their exact contents.
   */
  private static final List<String> PURE_CHAIN_QUERIES = List.of(
      "Quote", "Code", "liftCode", "unTypeQ", "reifyModule", "TExp");

  /**
   * Quoted-AST vocabulary covered by Slice 10 (See Note [PureTH Slice
   * 10 error diagnostics, variadic macros, and quoted AST shapes] in
   * {@code GhcJvm.Frontend.PureThSplice}): the type-application,
   * constructor/record, and {@code Lift}-deriving quotation names
   * cross-module quotes chain with. Naming one alongside a splice
   * marker stays pure; only a banned token refuses. Older vocabulary
   * lists are untouched: earlier slices pin their exact contents.
   */
  private static final List<String> PURE_QUOTE_REIFY = List.of(
      "AppTypeE", "ConE", "RecUpdE", "NormalC", "RecC", "InfixC",
      "FieldExp", "Lift", "DeriveLift", "lift");

  /**
   * Typed-quotation vocabulary covered by Slice 11 (See Note [PureTH
   * Slice 11 comment-aware CPP, token pasting, and expansion budgets]
   * in {@code GhcJvm.Frontend.PureThSplice}): the pure names upstream
   * typed quotes chain with. Naming one alongside a splice marker
   * stays pure; only a banned token refuses. Older vocabulary lists
   * are untouched: earlier slices pin their exact contents.
   */
  private static final List<String> PURE_TYPED_QUERIES = List.of(
      "unsafeCodeCoerce", "examineCode", "Lift_ByteArray");

  /**
   * Reification-descriptor vocabulary covered by Slice 12 (See Note
   * [PureTH Slice 12 include DAGs, VA-ANSI rendering, and reify
   * descriptors] in {@code GhcJvm.Frontend.PureThSplice}): the pure
   * {@code qReify}-family queries over the already-loaded interface
   * environment. Naming one alongside a splice marker stays pure;
   * only a banned token refuses. Older vocabulary lists are
   * untouched: earlier slices pin their exact contents.
   */
  private static final List<String> PURE_REIFY_QUERIES = List.of(
      "qReify", "reify", "qLookupName", "reifyInstances");

  /**
   * Declaration-splice vocabulary covered by Slice 13 (See Note
   * [PureTH Slice 13 radix literals, short-circuit, and decl splices]
   * in {@code GhcJvm.Frontend.PureThSplice}): the fresh-name
   * constructors upstream declaration splices freshen binders with,
   * plus the unqualified dependency alias the sandbox blanker
   * covers. {@code [d| ... |]} bodies are already splice-marked, so
   * they pass once their payload is pure; only a banned token
   * refuses. Older vocabulary lists are untouched: earlier slices pin
   * their exact contents.
   */
  private static final List<String> PURE_DECL_SPLICES = List.of(
      "qNewName", "newName", "addDependentFile");

  /**
   * Pattern-splice builder vocabulary covered by Slice 14 (See Note
   * [PureTH Slice 14 stringification, blue paint, and pattern
   * splices] in {@code GhcJvm.Frontend.PureThSplice}): the pure
   * {@code Q Pat} combinators upstream pattern splices build quoted
   * patterns with. Naming one alongside a splice marker stays pure;
   * only a banned token refuses. Older vocabulary lists are
   * untouched: earlier slices pin their exact contents.
   */
  private static final List<String> PURE_PAT_SPLICES = List.of(
      "conP", "varP", "tupP", "listP", "wildP",
      "litP", "sigP", "viewP", "tildeP", "bangP");

  /**
   * Lift-dictionary vocabulary covered by Slice 14 (See Note [PureTH
   * Slice 14 stringification, blue paint, and pattern splices] in
   * {@code GhcJvm.Frontend.PureThSplice}): the pure {@code Lift}
   * class, its deriving extension spelled both ways, and its
   * quotation methods. Naming one alongside a splice marker stays
   * pure; only a banned token refuses. Older vocabulary lists are
   * untouched: earlier slices pin their exact contents.
   */
  private static final List<String> PURE_LIFT_DICTS = List.of(
      "Lift", "DeriveLift", "DerivingLift", "lift", "liftTyped");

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

  /**
   * Deterministic expansion bounds covered by Slice 11 (See Note
   * [PureTH Slice 11 comment-aware CPP, token pasting, and expansion
   * budgets] in {@code GhcJvm.Frontend.PureThSplice}): substitution
   * sweeps per live content line and bytes per expanded line. A bomb
   * that neither converges nor fits fails closed under {@code
   * CatCppError} instead of hanging the build.
   */
  static final int MAX_CPP_EXPAND_DEPTH = 64;

  /** Bytes per expanded live line (see {@link #MAX_CPP_EXPAND_DEPTH}). */
  static final int MAX_CPP_EXPAND_BYTES = 65536;

  /** Bound on sibling sources classified per build: termination, never a pass. */
  private static final int MAX_SIBLING_FILES = 128;

  /** Bound on headers folded into one compilation unit: termination, never a pass. */
  private static final int MAX_THREADED_HEADERS = 128;

  /** Depth cap for nested header threading: termination, never a pass. */
  private static final int MAX_THREAD_DEPTH = 8;

  /** One conditional-group frame: outer conjunction, taken, else-seen, live. */
  private record CondFrame(boolean outer, boolean taken, boolean sawElse, boolean active) {}

  /** One function-like macro: parameter names and the raw body. */
  record FuncMacro(List<String> params, String body) {
    FuncMacro {
      Objects.requireNonNull(params, "params");
      Objects.requireNonNull(body, "body");
      params = List.copyOf(params);
    }
  }

  /**
   * The gate define environment: object-like bodies expand,
   * function-like names are defined for conditionals and expand
   * through {@code funcs} (See Note [PureTH Slice 9 function-like
   * CPP, elif chains, and staged reification] in {@code
   * GhcJvm.Frontend.PureThSplice}), and insertion order reports
   * file-local defines deterministically.
   */
  static final class CppDefineEnv {
    final Map<String, String> objects = new LinkedHashMap<>();
    final Set<String> functionLike = new LinkedHashSet<>();
    final Map<String, FuncMacro> funcs = new LinkedHashMap<>();
    final List<String> order = new ArrayList<>();

    boolean isDefined(String name) {
      return objects.containsKey(name)
          || functionLike.contains(name)
          || funcs.containsKey(name);
    }

    void defineObject(String name, String body) {
      if (!isDefined(name)) {
        order.add(name);
      }
      functionLike.remove(name);
      funcs.remove(name);
      objects.put(name, body);
    }

    void defineFunction(String name) {
      if (!isDefined(name)) {
        order.add(name);
      }
      objects.remove(name);
      funcs.remove(name);
      functionLike.add(name);
    }

    void defineFunc(String name, List<String> params, String body) {
      if (!isDefined(name)) {
        order.add(name);
      }
      objects.remove(name);
      functionLike.add(name);
      funcs.put(name, new FuncMacro(params, body));
    }

    void undefine(String name) {
      objects.remove(name);
      functionLike.remove(name);
      funcs.remove(name);
    }

    CppDefineEnv copy() {
      CppDefineEnv dup = new CppDefineEnv();
      dup.objects.putAll(objects);
      dup.functionLike.addAll(functionLike);
      dup.funcs.putAll(funcs);
      dup.order.addAll(order);
      return dup;
    }
  }

  /** One gate pass: emitted lines, active includes, env, conditional stack. */
  private static final class GatePass {
    final List<String> out = new ArrayList<>();
    final List<String> includes = new ArrayList<>();
    final List<String> quoteIncludes = new ArrayList<>();
    final CppDefineEnv env;
    final Deque<CondFrame> stack = new ArrayDeque<>();
    String cppError = null;
    final List<String> warnings = new ArrayList<>();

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
   * directive word. Directives hidden inside Haskell lexemes never
   * count: the decision runs over the masked logical lines. Mirrors
   * the Haskell {@code hasCppDirectives}. See Note [PureTH Slice 11
   * comment-aware CPP, token pasting, and expansion budgets] in {@code
   * GhcJvm.Frontend.PureThSplice}.
   */
  public static boolean hasCppDirectives(String source) {
    Objects.requireNonNull(source, "source");
    for (String[] pair : pairedLogicalLines(linesOf(source))) {
      if (isDirectiveLine(pair[1])) {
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

  /**
   * Active quote-spelled includes in source order: the edges the
   * driver resolves across the relative directory and {@code -I}
   * search dirs. Angle system headers stay out (see {@link
   * #activeIncludes}). Mirrors the Haskell {@code
   * activeQuoteIncludes}. See Note [PureTH Slice 12 include DAGs,
   * VA-ANSI rendering, and reify descriptors] in {@code
   * GhcJvm.Frontend.PureThSplice}.
   */
  public static List<String> activeQuoteIncludes(CppDefineEnv predefined, String source) {
    Objects.requireNonNull(predefined, "predefined");
    Objects.requireNonNull(source, "source");
    GatePass pass = runGatePass(predefined.copy(), source);
    return List.copyOf(pass.quoteIncludes);
  }

  /**
   * Quote-spelled includes active under the file-local defines.
   * Mirrors the Haskell {@code quoteIncludes}.
   */
  public static List<String> quoteIncludes(String source) {
    Objects.requireNonNull(source, "source");
    return activeQuoteIncludes(new CppDefineEnv(), source);
  }

  /**
   * First live {@code #error} message, if any: skipped branches
   * contribute nothing, exactly as the oracle ignores them. See Note
   * [PureTH Slice 10 error diagnostics, variadic macros, and quoted
   * AST shapes] in {@code GhcJvm.Frontend.PureThSplice}.
   */
  static Optional<String> cppErrorForCheck(CppDefineEnv predefined, String source) {
    Objects.requireNonNull(predefined, "predefined");
    Objects.requireNonNull(source, "source");
    GatePass pass = runGatePass(predefined.copy(), source);
    return Optional.ofNullable(pass.cppError);
  }

  /**
   * Live {@code #warning} messages in source order. A warning never
   * refuses; it is only observed, deterministically.
   */
  static List<String> cppWarningsForCheck(CppDefineEnv predefined, String source) {
    Objects.requireNonNull(predefined, "predefined");
    Objects.requireNonNull(source, "source");
    GatePass pass = runGatePass(predefined.copy(), source);
    return List.copyOf(pass.warnings);
  }

  /**
   * Renders the deterministic {@code --pure-th-log} lines for one
   * module: one line per live warning, in source order. The same
   * module and warnings always render the same lines.
   */
  static List<String> formatPureThLogForCheck(String moduleName, List<String> warnings) {
    Objects.requireNonNull(moduleName, "moduleName");
    Objects.requireNonNull(warnings, "warnings");
    List<String> lines = new ArrayList<>(warnings.size());
    for (String warning : warnings) {
      lines.add("pure-th-log " + moduleName + " warning: " + warning);
    }
    return List.copyOf(lines);
  }

  /** Runs the single gate pass over every logical line. */
  static GatePass runGatePass(CppDefineEnv env, String source) {
    GatePass pass = new GatePass(env);
    for (String[] pair : pairedLogicalLines(linesOf(source))) {
      gateLine(pass, pair[0], pair[1]);
    }
    return pass;
  }

  /**
   * Original and masked logical lines zipped in lockstep: the join
   * decision always follows the original line (the oracle joins
   * backslash continuations before it recognises Haskell lexemes),
   * while the masked line follows along so column-zero stays aligned.
   * Mirrors the Haskell {@code pairedLogicalLines}. See Note [PureTH
   * Slice 11 comment-aware CPP, token pasting, and expansion budgets]
   * in {@code GhcJvm.Frontend.PureThSplice}.
   */
  static List<String[]> pairedLogicalLines(List<String> physical) {
    List<String> masked = linesOf(maskHaskellLexemes(String.join("\n", physical)
        + (physical.isEmpty() ? "" : "\n")));
    List<String[]> pairs = new ArrayList<>(physical.size());
    for (int i = 0; i < physical.size(); i++) {
      pairs.add(new String[] {physical.get(i), i < masked.size() ? masked.get(i) : ""});
    }
    List<String[]> logical = new ArrayList<>(pairs.size());
    StringBuilder origBuf = null;
    StringBuilder maskedBuf = null;
    for (String[] pair : pairs) {
      if (origBuf == null) {
        origBuf = new StringBuilder(pair[0]);
        maskedBuf = new StringBuilder(pair[1]);
      } else {
        origBuf.append(pair[0]);
        maskedBuf.append(pair[1]);
      }
      if (!endsWithJoin(origBuf)) {
        logical.add(new String[] {origBuf.toString(), maskedBuf.toString()});
        origBuf = null;
        maskedBuf = null;
      } else {
        origBuf.setLength(origBuf.length() - 1);
        stripJoinBackslash(maskedBuf);
      }
    }
    if (origBuf != null) {
      stripJoinBackslash(maskedBuf);
      logical.add(new String[] {origBuf.toString(), maskedBuf.toString()});
    }
    return List.copyOf(logical);
  }

  /**
   * Drops one joining backslash off a masked continuation buffer when
   * it is visible there. The mask is length-preserving, so the last
   * masked character corresponds to the joining backslash the caller
   * just dropped from the original buffer; a lexeme-blanked
   * backslash stays put, so masked columns never shift. Mirrors the
   * Haskell {@code stripJoin}. See Note [PureTH Slice 11
   * comment-aware CPP, token pasting, and expansion budgets] in
   * {@code GhcJvm.Frontend.PureThSplice}.
   */
  private static void stripJoinBackslash(StringBuilder maskedBuf) {
    int n = maskedBuf.length();
    if (n > 0 && maskedBuf.charAt(n - 1) == '\\') {
      maskedBuf.setLength(n - 1);
    }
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

  /**
   * Classifies one line: directives drive the stack, live lines
   * expand. The directive decision runs over the masked line, while
   * directive payloads that name files are parsed from the original
   * line, whose quotes the mask blanks. See Note [PureTH Slice 11
   * comment-aware CPP, token pasting, and expansion budgets].
   */
  static void gateLine(GatePass pass, String origLine, String maskedLine) {
    if (!maskedLine.isEmpty() && maskedLine.charAt(0) == '#') {
      String[] word = directiveWordAfter(maskedLine.substring(1));
      if (CPP_DIRECTIVE_WORDS.contains(word[0])) {
        gateDirective(pass, origLine, maskedLine, word[0], word[1]);
      } else {
        gateContent(pass, maskedLine, origLine);
      }
    } else {
      gateContent(pass, maskedLine, origLine);
    }
  }

  /**
   * Emits a content line when live, expanding macros and token pastes
   * within the deterministic depth and byte budget. A bomb that
   * neither converges nor fits records the first diagnostic under
   * {@code CatCppError} instead of hanging the build. Structure comes
   * from the masked line (so lexeme-hidden macros never fire) while
   * call arguments are read off the length-aligned original line (so
   * stringified string literals substitute raw, exactly as the oracle
   * spells them). Mirrors the Haskell {@code gateContent}. See Note
   * [PureTH Slice 14 stringification, blue paint, and pattern
   * splices] in {@code GhcJvm.Frontend.PureThSplice}.
   */
  static void gateContent(GatePass pass, String maskedLine, String origLine) {
    if (pass.live()) {
      GateExpansion expanded =
          expandGateLine(pass.env.objects, pass.env.funcs, maskedLine, origLine);
      pass.out.add(expanded.text());
      if (expanded.error() != null && pass.cppError == null) {
        pass.cppError = expanded.error();
      }
    }
  }

  /** Handles one known directive (see the Haskell Note for the policy). */
  static void gateDirective(
      GatePass pass, String origLine, String maskedLine, String word, String expr) {
    switch (word) {
      case "define" -> {
        if (pass.live()) {
          String[] parsed = parseGateDefine(expr);
          if (parsed == null) {
            pass.out.add(maskedLine);
          } else if (parsed[1] == null) {
            pass.env.defineFunction(parsed[0]);
            String[] func = parseFuncDefine(expr);
            String bodyText = "";
            if (func != null && func[0].equals(parsed[0])) {
              List<String> params =
                  func[1].isEmpty() ? List.of() : List.of(func[1].split(","));
              pass.env.defineFunc(func[0], params, func[2]);
              bodyText = func[2];
            }
            pass.out.add(maskedLine);
            if (hasDanglingPaste(bodyText) && pass.cppError == null) {
              pass.cppError = "dangling ## in macro " + parsed[0];
            }
          } else {
            pass.env.defineObject(parsed[0], parsed[1]);
            pass.out.add(maskedLine);
            if (hasDanglingPaste(parsed[1]) && pass.cppError == null) {
              pass.cppError = "dangling ## in macro " + parsed[0];
            }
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
      case "if" -> {
        boolean outer = pass.live();
        pushGate(pass, evalGateIf(pass.env, expr));
        String ifError = evalGateIfError(pass.env, expr);
        if (outer && ifError != null && pass.cppError == null) {
          pass.cppError = ifError;
        }
      }
      case "elif" -> elifGate(pass, expr);
      case "else" -> elseGate(pass);
      case "endif" -> {
        if (!pass.stack.isEmpty()) {
          pass.stack.pop();
        }
      }
      case "include", "import" -> {
        String name = parseGateInclude(includeExprOf(origLine));
        if (name != null && pass.live()) {
          pass.includes.add(name);
          if (skipBlanks(includeExprOf(origLine)).startsWith("\"")) {
            pass.quoteIncludes.add(name);
          }
        }
      }
      case "error" -> {
        // A live #error fails the oracle build, so the gate records
        // the first live message for the fail-closed refusal below; a
        // skipped #error stays inert. See Note [PureTH Slice 10 error
        // diagnostics, variadic macros, and quoted AST shapes].
        if (pass.live() && pass.cppError == null) {
          pass.cppError = trimGate(skipBlanks(expr));
        }
      }
      case "warning" -> {
        // A live #warning never refuses -- the oracle compiles past it
        // -- so the gate only observes the message, in source order,
        // for the deterministic --pure-th-log rendering. A skipped
        // #warning stays inert.
        if (pass.live()) {
          pass.warnings.add(trimGate(skipBlanks(expr)));
        }
      }
      default -> {
        // #line and friends: dropped from the scan.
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
      String elifError = evalGateIfError(pass.env, expr);
      if (elifError != null && pass.cppError == null) {
        pass.cppError = elifError;
      }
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

  /**
   * The directive payload of an original include line: the mask
   * blanks the quotes this parses, so includes always read the
   * original line. Total: a non-directive line yields {@code ""}.
   */
  static String includeExprOf(String origLine) {
    if (!origLine.isEmpty() && origLine.charAt(0) == '#') {
      return directiveWordAfter(origLine.substring(1))[1];
    }
    return "";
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
   * null body marks a function-like name (defined for conditionals,
   * expanded through the {@code funcs} table). Null means malformed.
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
   * Parses a function-like {@code #define} payload: {@code [name,
   * params, body]}, where params are comma-joined (empty for {@code
   * F()}, trailing {@code ...} recorded as a final marker for {@code
   * #define DBG(fmt, ...)}) and the body has blank edges trimmed
   * (exactly as object bodies trim, and as the oracle normalizes).
   * The {@code (} must immediately follow the name, exactly as the
   * oracle requires of function-like invocations; a malformed list --
   * including a misplaced ellipsis -- returns null (the name stays
   * defined-only). See Note [PureTH Slice 10 error diagnostics,
   * variadic macros, and quoted AST shapes] in {@code
   * GhcJvm.Frontend.PureThSplice}.
   */
  static String[] parseFuncDefine(String expr) {
    String[] named = parseGateName(skipBlanks(expr));
    if (named == null || !named[1].startsWith("(")) {
      return null;
    }
    String tail = skipBlanks(named[1].substring(1));
    List<String> params = new ArrayList<>();
    if (tail.startsWith(")")) {
      return new String[] {named[0], "", trimGate(tail.substring(1))};
    }
    while (true) {
      String head = skipBlanks(tail);
      if (head.startsWith("...")) {
        String afterDots = skipBlanks(head.substring(3));
        if (!afterDots.startsWith(")")) {
          return null;
        }
        params.add("...");
        tail = afterDots.substring(1);
        break;
      }
      String[] param = parseGateName(head);
      if (param == null) {
        return null;
      }
      params.add(param[0]);
      String after = skipBlanks(param[1]);
      if (after.startsWith(",")) {
        tail = after.substring(1);
      } else if (after.startsWith(")")) {
        tail = after.substring(1);
        break;
      } else {
        return null;
      }
    }
    return new String[] {named[0], String.join(",", params), trimGate(tail)};
  }

  /**
   * Whether a parameter list is variadic: a trailing {@code ...}
   * marker, exactly as {@link #parseFuncDefine} records {@code
   * #define DBG(fmt, ...)}. See Note [PureTH Slice 10 error
   * diagnostics, variadic macros, and quoted AST shapes].
   */
  static boolean isVariadicParams(List<String> params) {
    return !params.isEmpty() && params.get(params.size() - 1).equals("...");
  }

  /** Fixed parameters: everything but the trailing {@code ...} marker. */
  static List<String> fixedParamsOf(List<String> params) {
    if (isVariadicParams(params)) {
      return List.copyOf(params.subList(0, params.size() - 1));
    }
    return List.copyOf(params);
  }

  /**
   * Joins variadic arguments with a single comma, verbatim and
   * untrimmed, exactly as the oracle's preprocessor leaves them.
   */
  static String joinVaArgs(List<String> varargs) {
    return String.join(",", varargs);
  }

  /** One function-like call: the argument texts and the remainder. */
  private record FuncCall(List<String> args, String rest) {}

  /**
   * Takes a function-like call's argument list: the text just after
   * the opening paren is scanned with nesting, strings, and
   * character literals honoured, and top-level commas split the
   * arguments. Null means the call never closes.
   */
  static FuncCall takeFuncCallArgs(String text) {
    List<String> done = new ArrayList<>();
    StringBuilder current = new StringBuilder();
    int depth = 0;
    int i = 0;
    while (i < text.length()) {
      char c = text.charAt(i);
      if (c == '"') {
        String[] lit = takeGateString(text.substring(i));
        current.append(lit[0]);
        i += lit[0].length();
      } else if (c == '\'') {
        String lit = takeGateCharLit(text.substring(i));
        if (lit == null) {
          current.append('\'');
          i++;
        } else {
          current.append(lit);
          i += lit.length();
        }
      } else if (c == '(') {
        current.append('(');
        depth++;
        i++;
      } else if (c == ')') {
        if (depth == 0) {
          done.add(current.toString());
          return new FuncCall(List.copyOf(done), text.substring(i + 1));
        }
        current.append(')');
        depth--;
        i++;
      } else if (c == ',' && depth == 0) {
        done.add(current.toString());
        current.setLength(0);
        i++;
      } else {
        current.append(c);
        i++;
      }
    }
    return null;
  }

  /**
   * Swallows one GNU {@code , ## __VA_ARGS__} extension per scan
   * position: with an empty trailing pack the comma, the paste, and
   * the name all die, otherwise the paste dies and the comma survives
   * ahead of the joined pack, exactly as the {@code clang -E} oracle
   * renders both. Blanks are tolerated around the comma, the paste,
   * and the name; strings and character literals are shielded. A
   * fixed-arity body (null) stays verbatim, so a bad call can only
   * refuse, never pass. Mirrors the Haskell {@code
   * applyVaCommaSwallow}. See Note [PureTH Slice 12 include DAGs,
   * VA-ANSI rendering, and reify descriptors] in {@code
   * GhcJvm.Frontend.PureThSplice}.
   */
  static String applyVaCommaSwallow(String vaText, String body) {
    if (vaText == null) {
      return body;
    }
    boolean empty = true;
    for (int t = 0; t < vaText.length(); t++) {
      if (!isBlank(vaText.charAt(t))) {
        empty = false;
        break;
      }
    }
    StringBuilder out = new StringBuilder(body.length());
    int i = 0;
    while (i < body.length()) {
      char c = body.charAt(i);
      if (c == '"') {
        String[] lit = takeGateString(body.substring(i));
        out.append(lit[0]);
        i += lit[0].length();
      } else if (c == '\'') {
        String lit = takeGateCharLit(body.substring(i));
        if (lit == null) {
          out.append('\'');
          i++;
        } else {
          out.append(lit);
          i += lit.length();
        }
      } else if (c == ',') {
        int j = i + 1;
        while (j < body.length() && isBlank(body.charAt(j))) {
          j++;
        }
        String[] named = null;
        if (j + 1 < body.length() && body.charAt(j) == '#' && body.charAt(j + 1) == '#') {
          int k = j + 2;
          while (k < body.length() && isBlank(body.charAt(k))) {
            k++;
          }
          named = parseGateName(body.substring(k));
          if (named != null && named[0].equals("__VA_ARGS__")) {
            if (!empty) {
              out.append(',').append(vaText);
            }
            i = k + named[0].length();
            continue;
          }
        }
        out.append(',');
        i++;
      } else {
        out.append(c);
        i++;
      }
    }
    return out.toString();
  }

  /**
   * Renders one stringified macro argument in the POSIX/ISO C99
   * spelling the {@code clang -E} oracle renders: blank edges
   * stripped, every interior blank run collapsed to a single space,
   * and every backslash and double quote escaped, wrapped in double
   * quotes. Single-space, quote-free arguments render exactly as
   * before, so every Slice 12 shape is unchanged. Mirrors the
   * Haskell {@code stringifyGateArg}. See Note [PureTH Slice 14
   * stringification, blue paint, and pattern splices] in {@code
   * GhcJvm.Frontend.PureThSplice}.
   */
  static String stringifyGateArg(String arg) {
    String trimmed = trimGate(arg);
    StringBuilder collapsed = new StringBuilder(trimmed.length() + 2);
    int i = 0;
    while (i < trimmed.length()) {
      char c = trimmed.charAt(i);
      if (isBlank(c)) {
        int j = i;
        while (j < trimmed.length() && isBlank(trimmed.charAt(j))) {
          j++;
        }
        if (j < trimmed.length()) {
          collapsed.append(' ');
        }
        i = j;
      } else if (c == '\\') {
        collapsed.append("\\\\");
        i++;
      } else if (c == '"') {
        collapsed.append("\\\"");
        i++;
      } else {
        collapsed.append(c);
        i++;
      }
    }
    return "\"" + collapsed + "\"";
  }

  /**
   * Substitutes bound parameters into a function body: parameter
   * names match on identifier boundaries (literals shielded). A lone
   * {@code #param} stringifies its argument through {@link
   * #stringifyGateArg} (blanks tolerated between {@code #} and the
   * name, so {@code # __VA_ARGS__} stringifies like {@code
   * #__VA_ARGS__}); {@code ##} pastes after substitution (see {@link
   * #applyTokenPaste}), so {@code CAT(run, IO)} becomes {@code runIO}
   * exactly as the oracle pastes it. A variadic call additionally
   * substitutes the joined trailing arguments for {@code __VA_ARGS__}
   * after {@link #applyVaCommaSwallow} settles the GNU comma
   * extension; a fixed body mentioning {@code __VA_ARGS__} stays
   * verbatim, so it can only refuse, never pass. See Note [PureTH
   * Slice 10 error diagnostics, variadic macros, and quoted AST
   * shapes] and See Note [PureTH Slice 11 comment-aware CPP, token
   * pasting, and expansion budgets] and See Note [PureTH Slice 12
   * include DAGs, VA-ANSI rendering, and reify descriptors] and See
   * Note [PureTH Slice 14 stringification, blue paint, and pattern
   * splices] in {@code GhcJvm.Frontend.PureThSplice}.
   */
  static String substFuncArgs(List<String> params, List<String> args, String body) {
    Map<String, String> bound = new LinkedHashMap<>();
    List<String> fixed = fixedParamsOf(params);
    String vaText = null;
    if (isVariadicParams(params)) {
      List<String> varargs = args.size() <= fixed.size()
          ? List.of()
          : args.subList(fixed.size(), args.size());
      vaText = joinVaArgs(varargs);
    }
    for (int k = 0; k < fixed.size() && k < args.size(); k++) {
      bound.put(fixed.get(k), args.get(k));
    }
    String swallowed = applyVaCommaSwallow(vaText, body);
    StringBuilder out = new StringBuilder(swallowed.length());
    int i = 0;
    while (i < swallowed.length()) {
      char c = swallowed.charAt(i);
      if (c == '"') {
        String[] lit = takeGateString(swallowed.substring(i));
        out.append(lit[0]);
        i += lit[0].length();
      } else if (c == '\'') {
        String lit = takeGateCharLit(swallowed.substring(i));
        if (lit == null) {
          out.append('\'');
          i++;
        } else {
          out.append(lit);
          i += lit.length();
        }
      } else if (c == '#') {
        if (i + 1 < swallowed.length() && swallowed.charAt(i + 1) == '#'
            && (i + 2 >= swallowed.length() || swallowed.charAt(i + 2) != '#')) {
          out.append("##");
          i += 2;
        } else if (i + 1 < swallowed.length() && swallowed.charAt(i + 1) == '#') {
          out.append('#');
          i++;
        } else {
          int k = i + 1;
          while (k < swallowed.length() && isBlank(swallowed.charAt(k))) {
            k++;
          }
          String[] named = parseGateName(swallowed.substring(k));
          String arg = named == null ? null : bound.get(named[0]);
          if (named != null && arg == null && named[0].equals("__VA_ARGS__") && vaText != null) {
            arg = vaText;
          }
          if (named != null && arg != null) {
            out.append(stringifyGateArg(arg));
            i = k + named[0].length();
          } else {
            out.append('#');
            i++;
          }
        }
      } else if (isGateIdentStart(c)) {
        int j = i + 1;
        while (j < swallowed.length() && isGateIdentChar(swallowed.charAt(j))) {
          j++;
        }
        String name = swallowed.substring(i, j);
        String arg = bound.get(name);
        if (arg == null && name.equals("__VA_ARGS__") && vaText != null) {
          arg = vaText;
        }
        out.append(arg == null ? name : arg);
        i = j;
      } else {
        out.append(c);
        i++;
      }
    }
    return applyTokenPaste(out.toString());
  }

  /** Whether a name is a {@code MIN_VERSION_<pkg>} predicate. */
  static boolean isMinVersionName(String name) {
    return name.startsWith("MIN_VERSION_");
  }

  /**
   * Decides an {@code #if} expression: {@code 1} is live, {@code 0}
   * is dead, a bare object-like {@code 1}/{@code 0} name decides over
   * its body, {@code MIN_VERSION_<pkg>(a,b,c)} decides over the
   * threaded {@code VERSION_<pkg>} triple, and a bare {@code
   * defined} query (nothing but blanks trailing) decides over the
   * environment. Anything the Slice 8 rules leave undecided falls
   * back to {@link #evalGateCompound}, which decides only compound
   * expressions over fully known macros; null means undecidable (the
   * {@code #if} group stays inactive while {@code #else} and
   * undecidable {@code #elif} stay live). See Note [PureTH Slice 8
   * name hygiene and versioned CPP] and See Note [PureTH Slice 9
   * function-like CPP, elif chains, and staged reification] in {@code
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
    Boolean defined = evalGateDefined(env, rest);
    if (defined != null) {
      return defined;
    }
    return evalGateCompound(env, rest);
  }

  /**
   * Decides a compound {@code #if} / {@code #elif} expression over
   * known macros (See Note [PureTH Slice 9 function-like CPP, elif
   * chains, and staged reification] in {@code
   * GhcJvm.Frontend.PureThSplice}): expands object-like and
   * function-like macros, substitutes {@code defined} queries, then
   * evaluates with C precedence. Null unless every identifier
   * resolves; an unknown name, a malformed {@code defined}, an
   * unexpandable call, a division by zero, or a parse failure keeps
   * the Slice 8 reading.
   */
  static Boolean evalGateCompound(CppDefineEnv env, String expr) {
    String expanded = expandGateExprText(
        env, env.objects, env.funcs, new LinkedHashSet<>(), expr);
    if (expanded == null) {
      return null;
    }
    List<GateTok> toks = lexGateExpr(applyTokenPaste(expanded));
    if (toks == null) {
      return null;
    }
    GateOutcome outcome = evalGateToks(toks);
    if (outcome.kind() != GateOutcome.VAL) {
      return null;
    }
    return !outcome.value().equals(BigInteger.ZERO);
  }

  /**
   * The live CPP error an {@code #if} / {@code #elif} expression
   * raises, if any: a division or remainder by zero on an evaluated
   * path (short-circuited paths never evaluate, so they never
   * raise). Unknown identifiers and malformed shapes yield null (the
   * branch keeps the undecided reading), exactly as before.
   * Mirrors the Haskell {@code evalGateIfError}. See Note [PureTH
   * Slice 13 radix literals, short-circuit, and decl splices] in
   * {@code GhcJvm.Frontend.PureThSplice}.
   */
  static String evalGateIfError(CppDefineEnv env, String expr) {
    String expanded = expandGateExprText(
        env, env.objects, env.funcs, new LinkedHashSet<>(), expr);
    if (expanded == null) {
      return null;
    }
    List<GateTok> toks = lexGateExpr(applyTokenPaste(expanded));
    if (toks == null) {
      return null;
    }
    GateOutcome outcome = evalGateToks(toks);
    return outcome.kind() == GateOutcome.ERR ? outcome.error() : null;
  }

  /**
   * Expands macros in an {@code #if} / {@code #elif} expression:
   * object-like names and well-formed function-like calls (painted
   * per name so a recursive macro terminates). A {@code
   * MIN_VERSION_*} predicate stays verbatim (the Slice 8 decision
   * owns it); an unknown name stays verbatim too (the lexer rejects
   * it, so the expression stays undecided). Null means the
   * expression is unexpandable (an unterminated call or an arity
   * mismatch): the caller keeps the branch live.
   */
  static String expandGateExprText(
      CppDefineEnv env,
      Map<String, String> objects,
      Map<String, FuncMacro> funcs,
      Set<String> painted,
      String text) {
    if (text.isEmpty()) {
      return "";
    }
    char c = text.charAt(0);
    if (!isGateIdentStart(c)) {
      String tail = expandGateExprText(env, objects, funcs, painted, text.substring(1));
      return tail == null ? null : c + tail;
    }
    int j = 1;
    while (j < text.length() && isGateIdentChar(text.charAt(j))) {
      j++;
    }
    String name = text.substring(0, j);
    String after = text.substring(j);
    if (name.equals("defined")) {
      // A defined query is decided inline over the full environment
      // and its argument is never expanded, exactly as the oracle
      // treats it.
      String[] query = parseDefinedQuery(env, skipBlanks(after));
      if (query == null) {
        return null;
      }
      String tail = expandGateExprText(env, objects, funcs, painted, query[1]);
      return tail == null ? null : query[0] + tail;
    }
    if (painted.contains(name) || isMinVersionName(name)) {
      String tail = expandGateExprText(env, objects, funcs, painted, after);
      return tail == null ? null : name + tail;
    }
    if (objects.containsKey(name)) {
      Set<String> inner = new LinkedHashSet<>(painted);
      inner.add(name);
      String body = expandGateExprText(env, objects, funcs, inner, objects.get(name));
      String tail = expandGateExprText(env, objects, funcs, painted, after);
      return body == null || tail == null ? null : body + tail;
    }
    FuncMacro func = funcs.get(name);
    if (func == null || !after.startsWith("(")) {
      String tail = expandGateExprText(env, objects, funcs, painted, after);
      return tail == null ? null : name + tail;
    }
    FuncCall call = takeFuncCallArgs(after.substring(1));
    if (call == null) {
      return null;
    }
    List<String> actual = call.args();
    List<String> fixed = fixedParamsOf(func.params());
    if (fixed.isEmpty() && actual.size() == 1 && actual.get(0).isEmpty()) {
      actual = List.of();
    }
    if (isVariadicParams(func.params())) {
      if (actual.size() < fixed.size()) {
        return null;
      }
    } else if (actual.size() != fixed.size()) {
      return null;
    }
    List<String> expandedArgs = new ArrayList<>(actual.size());
    for (String arg : actual) {
      String expanded = expandGateExprText(env, objects, funcs, painted, arg);
      if (expanded == null) {
        return null;
      }
      expandedArgs.add(expanded);
    }
    Set<String> inner = new LinkedHashSet<>(painted);
    inner.add(name);
    String substituted = substFuncArgs(func.params(), expandedArgs,
        func.body());
    String expandedSub = expandGateExprText(env, objects, funcs, inner, substituted);
    String tail = expandGateExprText(env, objects, funcs, painted, call.rest());
    return expandedSub == null || tail == null ? null : expandedSub + tail;
  }

  /**
   * Parses a {@code defined} query argument: {@code [value, rest]}
   * where value is {@code 1} when the name is defined and {@code 0}
   * otherwise. Null when the query is malformed.
   */
  static String[] parseDefinedQuery(CppDefineEnv env, String after) {
    if (after.startsWith("(")) {
      String[] parsed = parseGateName(skipBlanks(after.substring(1)));
      if (parsed == null) {
        return null;
      }
      String closing = skipBlanks(parsed[1]);
      if (!closing.startsWith(")")) {
        return null;
      }
      return new String[] {env.isDefined(parsed[0]) ? "1" : "0",
          closing.substring(1)};
    }
    String[] parsed = parseGateName(after);
    if (parsed == null) {
      return null;
    }
    return new String[] {env.isDefined(parsed[0]) ? "1" : "0", parsed[1]};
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

  /**
   * Decides a bare {@code defined} query; null when no query opens
   * here or when tokens trail it. A {@code defined} leading a longer
   * expression ({@code defined(A) && B}) stays undecided here so
   * {@link #evalGateCompound} decides the whole expression instead
   * of only its head.
   */
  static Boolean evalGateDefined(CppDefineEnv env, String rest) {
    if (!rest.startsWith("defined")) {
      return null;
    }
    String after = skipBlanks(rest.substring("defined".length()));
    if (after.startsWith("(")) {
      String[] parsed = parseGateName(skipBlanks(after.substring(1)));
      if (parsed == null) {
        return null;
      }
      String tail = skipBlanks(parsed[1]);
      if (!tail.startsWith(")") || !skipBlanks(tail.substring(1)).isEmpty()) {
        return null;
      }
      return env.isDefined(parsed[0]);
    }
    String[] parsed = parseGateName(after);
    if (parsed == null || !skipBlanks(parsed[1]).isEmpty()) {
      return null;
    }
    return env.isDefined(parsed[0]);
  }

  /** One compound-expression token: number, operator, paren, or unknown name. */
  private record GateTok(int kind, BigInteger num, String op, String name) {
    static final int NUM = 0;
    static final int OP = 1;
    static final int LPAREN = 2;
    static final int RPAREN = 3;
    static final int UNKNOWN = 4;
  }

  /**
   * One {@code #if} evaluation outcome: a value, an undecided shape
   * (an unknown identifier on an evaluated path, a malformed shape,
   * or a shift the evaluator refuses to materialise), or a live CPP
   * error (a division or remainder by zero on an evaluated path).
   * Short-circuit levels suppress the right-side outcome when the
   * left side already decides; every other level propagates errors
   * over undecided over values. Mirrors the Haskell {@code
   * GateOutcome}. See Note [PureTH Slice 13 radix literals,
   * short-circuit, and decl splices] in {@code
   * GhcJvm.Frontend.PureThSplice}.
   */
  record GateOutcome(int kind, BigInteger value, String error) {
    static final int VAL = 0;
    static final int UNDECIDED = 1;
    static final int ERR = 2;
  }

  /** A decided value outcome. */
  static GateOutcome gateVal(BigInteger value) {
    return new GateOutcome(GateOutcome.VAL, value, null);
  }

  /** An undecided-shape outcome. */
  static GateOutcome gateUndecided() {
    return new GateOutcome(GateOutcome.UNDECIDED, null, null);
  }

  /** A live CPP error outcome. */
  static GateOutcome gateErr(String message) {
    return new GateOutcome(GateOutcome.ERR, null, message);
  }

  /**
   * Tokenizes a compound expression. Anything but numbers, blanks,
   * parentheses, and C operators fails (null): strings, character
   * constants, ternaries, identifiers, and trailing punctuation all
   * keep the branch live.
   */
  static List<GateTok> lexGateExpr(String text) {
    List<GateTok> toks = new ArrayList<>();
    int i = 0;
    while (i < text.length()) {
      char c = text.charAt(i);
      if (c == ' ' || c == '\t' || c == '\n' || c == '\r') {
        i++;
      } else if (c == '(') {
        toks.add(new GateTok(GateTok.LPAREN, null, null, null));
        i++;
      } else if (c == ')') {
        toks.add(new GateTok(GateTok.RPAREN, null, null, null));
        i++;
      } else if (c >= '0' && c <= '9') {
        String head = text.substring(i);
        String[] number = parseGateNumber(head);
        if (number == null) {
          return null;
        }
        toks.add(new GateTok(GateTok.NUM, new BigInteger(number[0]), null, null));
        // number[1] is the unconsumed suffix: advance past the digits.
        i += head.length() - number[1].length();
      } else if (isGateIdentStart(c)) {
        // An unresolved identifier: unknown on an evaluated path
        // keeps the expression undecided, while a short-circuited
        // path never evaluates it, exactly as the oracle does.
        int j = i + 1;
        while (j < text.length() && isGateIdentChar(text.charAt(j))) {
          j++;
        }
        toks.add(new GateTok(GateTok.UNKNOWN, null, null, text.substring(i, j)));
        i = j;
      } else {
        String[] op = matchGateOp(text.substring(i));
        if (op == null) {
          return null;
        }
        toks.add(new GateTok(GateTok.OP, null, op[0], null));
        i += op[0].length();
      }
    }
    return List.copyOf(toks);
  }

  /**
   * Parses a non-negative number: decimal, {@code 0x} hexadecimal,
   * {@code 0b} binary, or {@code 0} octal, each with an optional
   * {@code U} / {@code L} suffix run ({@code 1U}, {@code 0xFFul}),
   * valued exactly as the oracle values them. Returns {@code
   * [value, rest]}, or null when no core digits follow a prefix, an
   * octal core meets {@code 8} / {@code 9}, or a suffix glues to an
   * identifier character. Mirrors the Haskell {@code
   * parseGateNumber}. See Note [PureTH Slice 13 radix literals,
   * short-circuit, and decl splices] in {@code
   * GhcJvm.Frontend.PureThSplice}.
   */
  static String[] parseGateNumber(String text) {
    BigInteger value;
    int j;
    if (text.startsWith("0x") || text.startsWith("0X")
        || text.startsWith("0b") || text.startsWith("0B")) {
      int base = (text.charAt(1) == 'b' || text.charAt(1) == 'B') ? 2 : 16;
      j = 2;
      int start = j;
      while (j < text.length() && isBaseDigit(text.charAt(j), base)) {
        j++;
      }
      if (j == start) {
        return null;
      }
      value = baseValue(text.substring(start, j), base);
    } else if (text.length() > 1 && text.charAt(0) == '0' && isDecDigit(text.charAt(1))) {
      j = 1;
      while (j < text.length() && isOctDigit(text.charAt(j))) {
        j++;
      }
      if (j == 1 || (j < text.length() && isDecDigit(text.charAt(j)))) {
        return null;
      }
      value = baseValue(text.substring(1, j), 8);
    } else {
      j = 0;
      while (j < text.length() && isDecDigit(text.charAt(j))) {
        j++;
      }
      if (j == 0) {
        return null;
      }
      value = baseValue(text.substring(0, j), 10);
    }
    int end = suffixEnd(text, j);
    if (end < 0) {
      return null;
    }
    return new String[] {value.toString(), text.substring(end)};
  }

  /** Whether a character is a decimal digit. */
  static boolean isDecDigit(char c) {
    return c >= '0' && c <= '9';
  }

  /** Whether a character is an octal digit. */
  static boolean isOctDigit(char c) {
    return c >= '0' && c <= '7';
  }

  /** Whether a character is a digit in the given radix. */
  static boolean isBaseDigit(char c, int base) {
    if (c >= '0' && c <= '9') {
      return c < '0' + base;
    }
    if (base == 16 && c >= 'a' && c <= 'f') {
      return true;
    }
    return base == 16 && c >= 'A' && c <= 'F';
  }

  /** Whether a character continues an integer suffix run ({@code U} / {@code L}). */
  static boolean isGateSuffix(char c) {
    return c == 'u' || c == 'U' || c == 'l' || c == 'L';
  }

  /**
   * End offset of the integer suffix run opening at {@code j}, or
   * {@code -1} when the suffix glues to an identifier character.
   */
  static int suffixEnd(String text, int j) {
    int k = j;
    while (k < text.length() && isGateSuffix(text.charAt(k))) {
      k++;
    }
    if (k < text.length() && isGateIdentChar(text.charAt(k))) {
      return -1;
    }
    return k;
  }

  /** Values an all-digit string in the given radix. */
  static BigInteger baseValue(String digits, int base) {
    BigInteger value = BigInteger.ZERO;
    BigInteger radix = BigInteger.valueOf(base);
    for (int k = 0; k < digits.length(); k++) {
      value = value.multiply(radix).add(BigInteger.valueOf(digitVal(digits.charAt(k))));
    }
    return value;
  }

  /** Values one radix digit. */
  static int digitVal(char c) {
    if (c <= '9') {
      return c - '0';
    }
    if (c <= 'F') {
      return c - 'A' + 10;
    }
    return c - 'a' + 10;
  }

  /**
   * Matches a C operator at the head: {@code [operator, rest]}, two
   * characters first, or null.
   */
  static String[] matchGateOp(String text) {
    String[] two = {"<<", ">>", "==", "!=", "<=", ">=", "&&", "||"};
    for (String op : two) {
      if (text.startsWith(op)) {
        return new String[] {op, text.substring(2)};
      }
    }
    if (!text.isEmpty() && "+-*/%<>&|^!~".indexOf(text.charAt(0)) >= 0) {
      return new String[] {text.substring(0, 1), text.substring(1)};
    }
    return null;
  }

  /**
   * Evaluates a tokenized {@code #if} expression with C precedence
   * ({@code ||} lowest, unary highest, parentheses override).
   * Division and remainder by zero, negative or gigantic shifts
   * (which would hang the evaluator), and trailing tokens all fail
   * (null).
   */
  static GateOutcome evalGateToks(List<GateTok> toks) {
    int[] pos = {0};
    GateOutcome value = parseGateOr(toks, pos);
    if (value == null) {
      return gateUndecided();
    }
    if (pos[0] != toks.size()) {
      return value.kind() == GateOutcome.ERR ? value : gateUndecided();
    }
    return value;
  }

  /** One left-associative binary level over the next-higher level. */
  static GateOutcome parseGateBinary(
      List<GateTok> toks, int[] pos,
      java.util.function.BiFunction<List<GateTok>, int[], GateOutcome> sub,
      Set<String> ops) {
    GateOutcome lhs = sub.apply(toks, pos);
    if (lhs == null) {
      return null;
    }
    while (pos[0] < toks.size()) {
      GateTok tok = toks.get(pos[0]);
      if (tok.kind() != GateTok.OP || !ops.contains(tok.op())) {
        return lhs;
      }
      pos[0]++;
      GateOutcome rhs = sub.apply(toks, pos);
      if (rhs == null) {
        return null;
      }
      lhs = combineGateOp(tok.op(), lhs, rhs);
    }
    return lhs;
  }

  /**
   * Combines one binary operator over two outcomes: an error on
   * either side stays an error, an undecided side without an error
   * stays undecided, and two values apply the operator. Division and
   * remainder by zero on two values raise the live CPP error with the
   * oracle's own words.
   */
  static GateOutcome combineGateOp(String op, GateOutcome lhs, GateOutcome rhs) {
    if (lhs.kind() == GateOutcome.ERR) {
      return lhs;
    }
    if (rhs.kind() == GateOutcome.ERR) {
      return rhs;
    }
    if (lhs.kind() == GateOutcome.UNDECIDED || rhs.kind() == GateOutcome.UNDECIDED) {
      return gateUndecided();
    }
    return applyGateOp(op, lhs.value(), rhs.value());
  }

  /**
   * Lowest precedence level ({@code ||}), left-associative with
   * strict right-hand short-circuiting: a nonzero left side decides
   * without evaluating the right side, exactly as the oracle does.
   */
  static GateOutcome parseGateOr(List<GateTok> toks, int[] pos) {
    GateOutcome lhs = parseGateAnd(toks, pos);
    if (lhs == null) {
      return null;
    }
    while (pos[0] < toks.size()) {
      GateTok tok = toks.get(pos[0]);
      if (tok.kind() != GateTok.OP || !tok.op().equals("||")) {
        return lhs;
      }
      pos[0]++;
      GateOutcome rhs = parseGateAnd(toks, pos);
      if (rhs == null) {
        return null;
      }
      lhs = orOutcome(lhs, rhs);
    }
    return lhs;
  }

  /** Combines one {@code ||} step with short-circuiting. */
  static GateOutcome orOutcome(GateOutcome lhs, GateOutcome rhs) {
    if (lhs.kind() == GateOutcome.ERR) {
      return lhs;
    }
    if (lhs.kind() == GateOutcome.UNDECIDED) {
      return gateUndecided();
    }
    if (!lhs.value().equals(BigInteger.ZERO)) {
      return gateVal(BigInteger.ONE);
    }
    return rhs;
  }

  /**
   * {@code &&} binds tighter than {@code ||}: a zero left side
   * decides without evaluating the right side, exactly as the oracle
   * does.
   */
  static GateOutcome parseGateAnd(List<GateTok> toks, int[] pos) {
    GateOutcome lhs = parseGateBitOr(toks, pos);
    if (lhs == null) {
      return null;
    }
    while (pos[0] < toks.size()) {
      GateTok tok = toks.get(pos[0]);
      if (tok.kind() != GateTok.OP || !tok.op().equals("&&")) {
        return lhs;
      }
      pos[0]++;
      GateOutcome rhs = parseGateBitOr(toks, pos);
      if (rhs == null) {
        return null;
      }
      lhs = andOutcome(lhs, rhs);
    }
    return lhs;
  }

  /** Combines one {@code &&} step with short-circuiting. */
  static GateOutcome andOutcome(GateOutcome lhs, GateOutcome rhs) {
    if (lhs.kind() == GateOutcome.ERR) {
      return lhs;
    }
    if (lhs.kind() == GateOutcome.UNDECIDED) {
      return gateUndecided();
    }
    if (lhs.value().equals(BigInteger.ZERO)) {
      return gateVal(BigInteger.ZERO);
    }
    return rhs;
  }

  static GateOutcome parseGateBitOr(List<GateTok> toks, int[] pos) {
    return parseGateBinary(toks, pos,
        PureThPhaseHook::parseGateBitXor, Set.of("|"));
  }

  static GateOutcome parseGateBitXor(List<GateTok> toks, int[] pos) {
    return parseGateBinary(toks, pos,
        PureThPhaseHook::parseGateBitAnd, Set.of("^"));
  }

  static GateOutcome parseGateBitAnd(List<GateTok> toks, int[] pos) {
    return parseGateBinary(toks, pos,
        PureThPhaseHook::parseGateEq, Set.of("&"));
  }

  static GateOutcome parseGateEq(List<GateTok> toks, int[] pos) {
    return parseGateBinary(toks, pos,
        PureThPhaseHook::parseGateRel, Set.of("==", "!="));
  }

  static GateOutcome parseGateRel(List<GateTok> toks, int[] pos) {
    return parseGateBinary(toks, pos,
        PureThPhaseHook::parseGateShift, Set.of("<=", ">=", "<", ">"));
  }

  static GateOutcome parseGateShift(List<GateTok> toks, int[] pos) {
    return parseGateBinary(toks, pos,
        PureThPhaseHook::parseGateAdd, Set.of("<<", ">>"));
  }

  static GateOutcome parseGateAdd(List<GateTok> toks, int[] pos) {
    return parseGateBinary(toks, pos,
        PureThPhaseHook::parseGateMul, Set.of("+", "-"));
  }

  static GateOutcome parseGateMul(List<GateTok> toks, int[] pos) {
    return parseGateBinary(toks, pos,
        PureThPhaseHook::parseGateUnary, Set.of("*", "/", "%"));
  }

  /**
   * Unary operators, parentheses, numbers, and unknowns. An unknown
   * identifier on an evaluated path keeps the outcome undecided;
   * operators propagate errors and undecided through.
   */
  static GateOutcome parseGateUnary(List<GateTok> toks, int[] pos) {
    if (pos[0] >= toks.size()) {
      return null;
    }
    GateTok tok = toks.get(pos[0]);
    if (tok.kind() == GateTok.OP && tok.op().equals("!")) {
      pos[0]++;
      GateOutcome value = parseGateUnary(toks, pos);
      if (value == null) {
        return null;
      }
      if (value.kind() != GateOutcome.VAL) {
        return value;
      }
      return value.value().equals(BigInteger.ZERO)
          ? gateVal(BigInteger.ONE) : gateVal(BigInteger.ZERO);
    }
    if (tok.kind() == GateTok.OP && tok.op().equals("~")) {
      pos[0]++;
      GateOutcome value = parseGateUnary(toks, pos);
      if (value == null) {
        return null;
      }
      if (value.kind() != GateOutcome.VAL) {
        return value;
      }
      return gateVal(value.value().not());
    }
    if (tok.kind() == GateTok.OP && tok.op().equals("-")) {
      pos[0]++;
      GateOutcome value = parseGateUnary(toks, pos);
      if (value == null) {
        return null;
      }
      if (value.kind() != GateOutcome.VAL) {
        return value;
      }
      return gateVal(value.value().negate());
    }
    if (tok.kind() == GateTok.OP && tok.op().equals("+")) {
      pos[0]++;
      return parseGateUnary(toks, pos);
    }
    if (tok.kind() == GateTok.LPAREN) {
      pos[0]++;
      GateOutcome value = parseGateOr(toks, pos);
      if (value == null
          || pos[0] >= toks.size()
          || toks.get(pos[0]).kind() != GateTok.RPAREN) {
        return null;
      }
      pos[0]++;
      return value;
    }
    if (tok.kind() == GateTok.NUM) {
      pos[0]++;
      return gateVal(tok.num());
    }
    if (tok.kind() == GateTok.UNKNOWN) {
      pos[0]++;
      return gateUndecided();
    }
    return null;
  }

  /**
   * Applies one binary operator to two values. Shifts and division
   * mirror the oracle: truncating division, arithmetic right shifts,
   * and no materialised gigantic shifts (those stay undecided).
   */
  static GateOutcome applyGateOp(String op, BigInteger lhs, BigInteger rhs) {
    return switch (op) {
      case "||" -> (!lhs.equals(BigInteger.ZERO) || !rhs.equals(BigInteger.ZERO))
          ? gateVal(BigInteger.ONE) : gateVal(BigInteger.ZERO);
      case "&&" -> (!lhs.equals(BigInteger.ZERO) && !rhs.equals(BigInteger.ZERO))
          ? gateVal(BigInteger.ONE) : gateVal(BigInteger.ZERO);
      case "|" -> gateVal(lhs.or(rhs));
      case "^" -> gateVal(lhs.xor(rhs));
      case "&" -> gateVal(lhs.and(rhs));
      case "==" -> gateVal(lhs.equals(rhs) ? BigInteger.ONE : BigInteger.ZERO);
      case "!=" -> gateVal(lhs.equals(rhs) ? BigInteger.ZERO : BigInteger.ONE);
      case "<" -> gateVal(lhs.compareTo(rhs) < 0 ? BigInteger.ONE : BigInteger.ZERO);
      case "<=" -> gateVal(lhs.compareTo(rhs) <= 0 ? BigInteger.ONE : BigInteger.ZERO);
      case ">" -> gateVal(lhs.compareTo(rhs) > 0 ? BigInteger.ONE : BigInteger.ZERO);
      case ">=" -> gateVal(lhs.compareTo(rhs) >= 0 ? BigInteger.ONE : BigInteger.ZERO);
      case "<<" -> shiftGate(lhs, rhs, true);
      case ">>" -> shiftGate(lhs, rhs, false);
      case "+" -> gateVal(lhs.add(rhs));
      case "-" -> gateVal(lhs.subtract(rhs));
      case "*" -> gateVal(lhs.multiply(rhs));
      case "/" -> rhs.equals(BigInteger.ZERO)
          ? gateErr("division by zero in preprocessor expression")
          : gateVal(lhs.divide(rhs));
      case "%" -> rhs.equals(BigInteger.ZERO)
          ? gateErr("remainder by zero in preprocessor expression")
          : gateVal(lhs.remainder(rhs));
      default -> gateUndecided();
    };
  }

  /**
   * Shifts with the oracle's failure modes: a negative or gigantic
   * shift (which would hang the evaluator) stays undecided instead.
   * Right shifts are arithmetic, like the oracle's.
   */
  static GateOutcome shiftGate(BigInteger lhs, BigInteger rhs, boolean left) {
    if (rhs.signum() < 0 || rhs.compareTo(BigInteger.valueOf(1024)) > 0) {
      return gateUndecided();
    }
    int count = rhs.intValue();
    return gateVal(left ? lhs.shiftLeft(count) : lhs.shiftRight(count));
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

  /**
   * One bounded line expansion: the expanded text (truncated to {@link
   * #MAX_CPP_EXPAND_BYTES} on a budget breach) and the breach
   * diagnostic, if any. A bomb that neither converges within {@link
   * #MAX_CPP_EXPAND_DEPTH} sweeps nor fits the byte budget fails
   * closed under {@code CatCppError} instead of hanging the build.
   */
  record GateExpansion(String error, String text) {}

  /**
   * Expands object-like macros, well-formed function-like calls, and
   * token pastes on one line to a bounded fixpoint within the
   * deterministic depth and byte budget. Anything malformed (an
   * unterminated call, an arity mismatch, or an original line the
   * mask misaligns) stays verbatim, so it can only refuse, never
   * pass. A sweep that reproduces an earlier line state returns it
   * instead of looping, so self-referential and mutually recursive
   * macros expand finitely without consuming the depth or byte
   * budgets; genuine fan-out never repeats a state and keeps the
   * budget refusal. Structure comes from the masked line while call
   * arguments are read off the length-aligned original line, so
   * stringified string literals substitute raw exactly as the oracle
   * spells them. Mirrors the Haskell {@code expandGateLine}. See
   * Note [PureTH Slice 14 stringification, blue paint, and pattern
   * splices] in {@code GhcJvm.Frontend.PureThSplice}.
   */
  static GateExpansion expandGateLine(
      Map<String, String> objects, Map<String, FuncMacro> funcs,
      String maskedLine, String origLine) {
    List<String> seen = new ArrayList<>();
    seen.add(maskedLine);
    String current = maskedLine;
    String currentOrig = origLine;
    for (int n = 0; n < MAX_CPP_EXPAND_DEPTH; n++) {
      if (current.length() > MAX_CPP_EXPAND_BYTES) {
        return new GateExpansion(
            "macro expansion exceeds " + MAX_CPP_EXPAND_BYTES + " bytes",
            current.substring(0, MAX_CPP_EXPAND_BYTES));
      }
      String next = applyTokenPaste(expandOnce(objects, funcs, current, currentOrig));
      if (next.equals(current)) {
        return new GateExpansion(null, current);
      }
      if (seen.contains(next)) {
        return new GateExpansion(null, next);
      }
      seen.add(next);
      current = next;
      currentOrig = next;
    }
    if (current.length() > MAX_CPP_EXPAND_BYTES) {
      return new GateExpansion(
          "macro expansion exceeds " + MAX_CPP_EXPAND_BYTES + " bytes",
          current.substring(0, MAX_CPP_EXPAND_BYTES));
    }
    return new GateExpansion("macro expansion exceeds recursion depth", current);
  }

  /**
   * One identifier-substitution sweep, literals shielded. Structure
   * (macro names, call parens, literals) comes from the masked line
   * while call arguments are read off the length-aligned original
   * line, so string literals inside arguments substitute raw exactly
   * as the oracle spells them; source-lexeme interiors stay blanked
   * in the output. Mirrors the Haskell {@code expandGateLine}
   * sweep. See Note [PureTH Slice 14 stringification, blue paint,
   * and pattern splices] in {@code GhcJvm.Frontend.PureThSplice}.
   */
  static String expandOnce(
      Map<String, String> objects, Map<String, FuncMacro> funcs,
      String masked, String orig) {
    String src = orig.length() == masked.length() ? orig : masked;
    StringBuilder out = new StringBuilder(masked.length() + 16);
    int i = 0;
    while (i < masked.length()) {
      char mc = masked.charAt(i);
      if (mc == '"') {
        String[] lit = takeGateString(masked.substring(i));
        out.append(lit[0]);
        i += lit[0].length();
      } else if (mc == '\'') {
        String lit = takeGateCharLit(masked.substring(i));
        if (lit == null) {
          out.append('\'');
          i++;
        } else {
          out.append(lit);
          i += lit.length();
        }
      } else if (isGateIdentStart(mc)) {
        int j = i + 1;
        while (j < masked.length() && isGateIdentChar(masked.charAt(j))) {
          j++;
        }
        String name = masked.substring(i, j);
        String maskedAfter = masked.substring(j);
        String origAfter = src.substring(j);
        String body = objects.get(name);
        if (body != null) {
          out.append(body);
          i = j;
          continue;
        }
        FuncMacro func = funcs.get(name);
        if (func == null || !maskedAfter.startsWith("(") || !origAfter.startsWith("(")) {
          out.append(name);
          i = j;
          continue;
        }
        FuncCall maskedCall = takeFuncCallArgs(maskedAfter.substring(1));
        FuncCall origCall = takeFuncCallArgs(origAfter.substring(1));
        if (maskedCall == null || origCall == null) {
          out.append(name);
          i = j;
          continue;
        }
        List<String> actual = origCall.args();
        List<String> callFixed = fixedParamsOf(func.params());
        if (callFixed.isEmpty()
            && actual.size() == 1
            && actual.get(0).isEmpty()) {
          actual = List.of();
        }
        if (isVariadicParams(func.params())) {
          if (actual.size() < callFixed.size()) {
            out.append(name);
            i = j;
            continue;
          }
        } else if (actual.size() != callFixed.size()) {
          out.append(name);
          i = j;
          continue;
        }
        out.append(substFuncArgs(func.params(), actual, func.body()));
        i = j + (maskedAfter.length() - maskedCall.rest().length());
      } else {
        out.append(mc);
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

  /**
   * Whether a macro body has a dangling token-paste at either edge: a
   * {@code ##} with no live token on one side, which the oracle
   * rejects. Comma-{@code ##} spellings never count here (the GNU
   * extension stays verbatim by rule, never an error). Mirrors the
   * Haskell {@code hasDanglingPaste}. See Note [PureTH Slice 11
   * comment-aware CPP, token pasting, and expansion budgets].
   */
  static boolean hasDanglingPaste(String body) {
    String trimmed = trimGate(body);
    return trimmed.startsWith("##") || trimmed.endsWith("##");
  }

  /**
   * Applies one left-to-right token-paste sweep: every {@code ##}
   * with live identifier tokens on both sides pastes (surrounding
   * blanks removed, so {@code run ## IO} becomes {@code runIO}). A
   * {@code ##} beside a comma (the GNU {@code , ## __VA_ARGS__}
   * extension), beside a non-token (unboxed {@code 3##} literals and
   * operators never glue), at either edge, or doubled ({@code ###})
   * stays verbatim, so a bad paste can only refuse, never pass. The
   * scan runs over the banned-table input after expansion, so a
   * pasted {@code runIO} still fails closed. Mirrors the Haskell
   * {@code applyTokenPaste}.
   */
  static String applyTokenPaste(String text) {
    StringBuilder out = new StringBuilder(text.length());
    int i = 0;
    while (i < text.length()) {
      if (text.charAt(i) == '#'
          && i + 1 < text.length()
          && text.charAt(i + 1) == '#') {
        if (i + 2 < text.length() && text.charAt(i + 2) == '#') {
          out.append("##");
          i += 2;
          continue;
        }
        int left = out.length();
        while (left > 0 && isBlank(out.charAt(left - 1))) {
          left--;
        }
        int right = i + 2;
        while (right < text.length() && isBlank(text.charAt(right))) {
          right++;
        }
        boolean leftBlocked = left == 0
            || out.charAt(left - 1) == ','
            || !isGateIdentChar(out.charAt(left - 1));
        boolean rightBlocked = right >= text.length()
            || text.charAt(right) == ','
            || text.charAt(right) == '#'
            || !isGateIdentChar(text.charAt(right));
        if (leftBlocked || rightBlocked) {
          out.append("##");
          i += 2;
        } else {
          out.setLength(left);
          i = right;
        }
      } else {
        out.append(text.charAt(i));
        i++;
      }
    }
    return out.toString();
  }

  /**
   * Blanks Haskell lexemes the oracle's preprocessor never reads
   * directives or macro names from: nested {@code {- ... -}} block
   * comments, {@code --} line comments (a blank or end follows the
   * dashes), string and character literals, and named quasi-quote
   * bodies. Newlines are preserved so line structure never shifts;
   * quasi-quote openers ({@code [name|}) and closers ({@code |]})
   * stay visible so unknown quoters still fail closed. Anything
   * unrecognised stays visible: under-masking only ever refuses,
   * never passes. Mirrors the Haskell {@code maskHaskellLexemes}.
   */
  static String maskHaskellLexemes(String source) {
    StringBuilder out = new StringBuilder(source.length());
    int i = 0;
    int n = source.length();
    while (i < n) {
      char c = source.charAt(i);
      if (c == '{' && i + 2 < n
          && source.charAt(i + 1) == '-'
          && source.charAt(i + 2) == '#') {
        out.append("{-#");
        i += 3;
      } else if (c == '{' && i + 1 < n && source.charAt(i + 1) == '-') {
        out.append("  ");
        i += 2;
        int depth = 1;
        while (i < n && depth > 0) {
          char d = source.charAt(i);
          if (d == '\n') {
            out.append('\n');
            i++;
          } else if (d == '{' && i + 1 < n && source.charAt(i + 1) == '-') {
            out.append("  ");
            i += 2;
            depth++;
          } else if (d == '-' && i + 1 < n && source.charAt(i + 1) == '}') {
            out.append("  ");
            i += 2;
            depth--;
          } else {
            out.append(' ');
            i++;
          }
        }
      } else if (c == '-'
          && i + 1 < n
          && source.charAt(i + 1) == '-'
          && (i + 2 >= n || isBlank(source.charAt(i + 2)))) {
        out.append("  ");
        i += 2;
        while (i < n && source.charAt(i) != '\n') {
          out.append(' ');
          i++;
        }
      } else if (c == '"') {
        out.append(' ');
        i++;
        while (i < n && source.charAt(i) != '"') {
          char d = source.charAt(i);
          if (d == '\n') {
            out.append('\n');
            i++;
          } else if (d == '\\' && i + 1 < n) {
            if (source.charAt(i + 1) == '\n') {
              out.append(' ').append('\n');
            } else {
              out.append("  ");
            }
            i += 2;
          } else {
            out.append(' ');
            i++;
          }
        }
        if (i < n) {
          out.append(' ');
          i++;
        }
      } else if (c == '\'') {
        int end = matchCharLitEnd(source, i);
        if (end >= 0) {
          for (int k = i; k < end; k++) {
            out.append(' ');
          }
          i = end;
        } else {
          out.append('\'');
          i++;
        }
      } else if (c == '[') {
        String[] quasi = matchQuasiOpen(source, i);
        if (quasi != null) {
          out.append(quasi[0]);
          i += quasi[0].length();
          while (i < n && !(source.charAt(i) == '|'
              && i + 1 < n
              && source.charAt(i + 1) == ']')) {
            char d = source.charAt(i);
            if (d == '\n') {
              out.append('\n');
              i++;
            } else if (d == '\\' && i + 1 < n) {
              if (source.charAt(i + 1) == '\n') {
                out.append(' ').append('\n');
              } else {
                out.append("  ");
              }
              i += 2;
            } else {
              out.append(' ');
              i++;
            }
          }
          if (i < n) {
            out.append("|]");
            i += 2;
          }
        } else {
          out.append('[');
          i++;
        }
      } else {
        out.append(c);
        i++;
      }
    }
    return out.toString();
  }

  /**
   * End offset (exclusive) of a character literal opening at {@code
   * at}: {@code 'c'} or an escaped {@code '\c'}. Returns {@code -1}
   * when no literal opens here (a lone tick, as in {@code f'}, is not
   * a literal).
   */
  private static int matchCharLitEnd(String source, int at) {
    int n = source.length();
    if (at + 3 < n && source.charAt(at + 1) == '\\' && source.charAt(at + 3) == '\'') {
      return at + 4;
    }
    if (at + 2 < n
        && source.charAt(at + 1) != '\n'
        && source.charAt(at + 1) != '\\'
        && source.charAt(at + 2) == '\'') {
      return at + 3;
    }
    return -1;
  }

  /**
   * The visible quasi-quote opener at {@code at}: {@code [name|} for
   * a named quoter outside the quote kinds, or null when no named
   * quasi-quote opens here.
   */
  private static String[] matchQuasiOpen(String source, int at) {
    int n = source.length();
    int j = at + 1;
    if (j >= n || !isQuoterHead(source.charAt(j))) {
      return null;
    }
    int k = j + 1;
    while (k < n && isQuoterTail(source.charAt(k))) {
      k++;
    }
    if (k >= n || source.charAt(k) != '|') {
      return null;
    }
    String name = source.substring(j, k);
    if (QUOTE_KINDS.contains(name)) {
      return null;
    }
    return new String[] {"[" + name + "|"};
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
      String[] func = parseFuncDefine(payload);
      if (func != null && func[0].equals(parsed[0])) {
        int eq = func[2].indexOf('=');
        if (eq >= 0) {
          List<String> params = func[1].isEmpty()
              ? List.of()
              : List.of(func[1].split(","));
          env.defineFunc(func[0], params, func[2].substring(eq + 1));
          return;
        }
      }
      env.defineFunction(parsed[0]);
    } else if (after.startsWith("=")) {
      env.defineObject(parsed[0], after.substring(1));
    } else if (after.isEmpty()) {
      env.defineObject(parsed[0], "1");
    }
  }

  /**
   * Adds one {@code -i} / {@code -I} value to {@code dirs}, splitting a
   * path-list value on the platform path separator exactly as GHC
   * does (oracle-verified: {@code ghc -isub:.} and {@code ghc -Iinc:.}
   * both resolve through every segment; w273-s1e multi-unit parity).
   * An empty segment names the invocation directory. A single-segment
   * value adds exactly one dir, so legacy argv reads byte-identical.
   */
  private static void addSplitDirs(List<Path> dirs, Path cwd, String value) {
    for (String segment : value.split(java.util.regex.Pattern.quote(
        java.io.File.pathSeparator), -1)) {
      dirs.add(segment.isEmpty() ? cwd : cwd.resolve(segment).normalize());
    }
  }

  /**
   * Include dirs from {@code -I} spellings (joined {@code -Idir},
   * {@code -I=dir}, and the split {@code -I dir} shape test drivers
   * emit) plus the parent directory of any {@code -include <file>}
   * header forced ahead of the source, resolved absolute against
   * the invocation directory (the resident worker's cwd may differ,
   * so relative spellings must never ride the process cwd). A bare
   * trailing {@code -I} with no following token adds nothing.
   * See Note [PureTH MachDeps GHC header resolution].
   */
  static List<Path> includeDirsFromFlags(List<String> extraArgs, Path invocationCwd) {
    List<Path> dirs = new ArrayList<>();
    Path cwd = invocationCwd.toAbsolutePath().normalize();
    for (int i = 0; i < extraArgs.size(); i++) {
      String arg = extraArgs.get(i);
      if (SourceDriver.FRONTEND_VALUE_FLAGS.contains(arg)) {
        i++;
      } else if (arg.equals("-I") && i + 1 < extraArgs.size()) {
        addSplitDirs(dirs, cwd, extraArgs.get(++i));
      } else if (arg.startsWith("-I=") && arg.length() > 3) {
        addSplitDirs(dirs, cwd, arg.substring(3));
      } else if (arg.startsWith("-I") && arg.length() > 2) {
        addSplitDirs(dirs, cwd, arg.substring(2));
      } else if (arg.equals("-include") && i + 1 < extraArgs.size()) {
        addIncludeFileDir(dirs, cwd, extraArgs.get(++i));
      } else if (arg.startsWith("-include") && arg.length() > 8) {
        addIncludeFileDir(dirs, cwd, arg.substring(8));
      }
    }
    return List.copyOf(dirs);
  }

  /** Adds the parent directory of a forced {@code -include} header. */
  private static void addIncludeFileDir(List<Path> dirs, Path cwd, String header) {
    Path parent = cwd.resolve(header).normalize().getParent();
    if (parent != null) {
      dirs.add(parent);
    }
  }

  /**
   * Import dirs from {@code -i} spellings (joined, {@code -i=dir},
   * and split), resolved absolute against the invocation directory.
   * Exact-value flags (such as {@code -ignore-package}) are skipped
   * with their value first.
   */
  static List<Path> importDirsFromFlags(List<String> extraArgs, Path invocationCwd) {
    List<Path> dirs = new ArrayList<>();
    Path cwd = invocationCwd.toAbsolutePath().normalize();
    for (int i = 0; i < extraArgs.size(); i++) {
      String arg = extraArgs.get(i);
      if (SourceDriver.FRONTEND_VALUE_FLAGS.contains(arg)) {
        i++;
      } else if (arg.equals("-i") && i + 1 < extraArgs.size()) {
        addSplitDirs(dirs, cwd, extraArgs.get(++i));
      } else if (arg.startsWith("-i=") && arg.length() > 3) {
        addSplitDirs(dirs, cwd, arg.substring(3));
      } else if (arg.startsWith("-i") && arg.length() > 2) {
        addSplitDirs(dirs, cwd, arg.substring(2));
      }
    }
    return List.copyOf(dirs);
  }

  /** Environment variable naming an explicit GHC include directory. */
  static final String GHC_INCLUDE_DIR_ENV = "GHC_JVM_GHC_INCLUDE_DIR";

  /** Environment variable naming the GHC libdir holding RTS headers. */
  static final String GHC_LIBDIR_ENV = "GHC_JVM_GHC_LIBDIR";

  /** System property mirroring {@link #GHC_INCLUDE_DIR_ENV}. */
  static final String GHC_INCLUDE_DIR_PROP = "ghcjvm.ghc.include.dir";

  /** System property mirroring {@link #GHC_LIBDIR_ENV}. */
  static final String GHC_LIBDIR_PROP = "ghcjvm.ghc.libdir";

  /** System property naming the {@code ghc} binary for header lookup. */
  static final String GHC_BINARY_PROP = "ghcjvm.ghc";

  /**
   * Basenames of the GHC/RTS platform headers the oracle's CPP finds
   * without any user {@code -I} (the RTS include directory
   * of the installed GHC). A quote-include naming one of these that
   * no search dir can locate defers to the frontend exactly like an
   * angle include; every other missing quote-include still fails
   * closed. See Note [PureTH MachDeps GHC header resolution].
   */
  static final Set<String> GHC_SYSTEM_HEADER_BASENAMES = Set.of(
      "MachDeps.h", "ghcautoconf.h", "ghcplatform.h", "ghcversion.h",
      "ghcconfig.h", "HsFFI.h", "Rts.h", "RtsAPI.h", "RtsSymbols.h",
      "Stg.h", "DerivedConstants.h", "Cmm.h", "Jumps.h");

  /** Whether an include names a known GHC/RTS system header. */
  static boolean isGhcSystemHeader(String include) {
    String name = include.replace('\\', '/');
    if (name.startsWith("rts/") || name.startsWith("stg/")) {
      return true;
    }
    int slash = name.lastIndexOf('/');
    String base = slash >= 0 ? name.substring(slash + 1) : name;
    return GHC_SYSTEM_HEADER_BASENAMES.contains(base);
  }

  /*
   * Note [PureTH system C header CPP hygiene (w274)]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * A C header is not a Haskell splice: words such as {@code socket}
   * in {@code ghcautoconf.h}'s own comments ({@code /* Enable X/Open
   * compliant socket functions ... }{@code *\/}) or its {@code
   * #define HAVE_SYS_SOCKET_H} line, and a {@code $name} spelling in
   * a comment ({@code printf$LDBLStub}), must never reach the Haskell
   * banned-token table (job-1792: {@code module ghcautoconf.h refused
   * [CatNetworkIO] socket} on cgrun071/cgrun075 once {@code
   * #include "MachDeps.h"} resolved). GHC/RTS system headers -- a
   * known system basename, an {@code rts/} or {@code stg/} include,
   * or any file resolved under the GHC include dirs -- are therefore
   * judged for CPP hygiene only: the
   * quote-include graph (missing/cyclic, system headers deferred
   * exactly as before) and live {@code #error} under the threaded
   * define environment, in include order. Their {@code #define}s
   * still thread into the includer, so a macro that expands to a
   * banned token refuses at the Haskell splice that uses it, never
   * at the header that merely defines it. User headers outside the
   * GHC include dirs keep the full scan: a project {@code .h} whose
   * text splices Haskell (the Slice 5 {@code evil.h} shape) still
   * refuses at the header itself.
   */

  /** Whether an attribution label names a known GHC/RTS system header. */
  static boolean isSystemCppHeaderLabel(String label) {
    return label != null && isGhcSystemHeader(label);
  }

  /**
   * Whether a file is judged as a C system header only: its label or
   * filename names one, or it resolves under a GHC include dir.
   * Haskell sources are never system headers, wherever they sit.
   */
  static boolean isSystemCppHeader(String label, Path file) {
    if (isSystemCppHeaderLabel(label)) {
      return true;
    }
    if (file == null) {
      return false;
    }
    Path name = file.getFileName();
    String base = name == null ? "" : name.toString();
    // Haskell sources never qualify; a known system basename does,
    // even when resolved outside the GHC include dirs.
    if (base.endsWith(".hs") || base.endsWith(".lhs")) {
      return false;
    }
    if (isGhcSystemHeader(base)) {
      return true;
    }
    Path abs = file.toAbsolutePath().normalize();
    for (Path dir : ghcHeaderDirs()) {
      if (abs.startsWith(dir)) {
        return true;
      }
    }
    return false;
  }

  /**
   * CPP-hygiene verdict for one C system header: a live {@code
   * #error} under {@code env} refuses under {@code CatCppError};
   * every Haskell banned token in C comments, identifiers, or
   * {@code #define} lines is inert. See Note [PureTH system C header
   * CPP hygiene (w274)].
   */
  private static Optional<HookRefusal> cppHygieneRefusal(
      String label, String text, CppDefineEnv env, String via) {
    Optional<String> error = cppErrorForCheck(env, text);
    if (error.isEmpty()) {
      return Optional.empty();
    }
    return Optional.of(new HookRefusal("beforeFrontend",
        "pureth: module " + label + " refused [CatCppError] error -- "
            + "live CPP stops the build (" + error.get() + ");"
            + " select a supported configuration or remove the directive instead"
            + via + " (no iserv)"));
  }

  /**
   * First live {@code #error} in a transitively quote-included C
   * system header, judged in include order under the environment
   * threaded from {@code predefined} exactly like {@link
   * #threadHeaderDefines}: the oracle CPP stops on it, so the gate
   * does too -- attributed to the includer. Missing headers are left
   * to {@link #includeGraphError} (which runs first and defers known
   * system headers) and unreadable ones pass for the frontend.
   * Bounded like the threading walk. See Note [PureTH system C header
   * CPP hygiene (w274)].
   */
  private static Optional<String> firstHeaderCppError(
      CppDefineEnv threaded, Path parent, String text, List<Path> includeDirs,
      Set<Path> visited, int depth, int[] budget) {
    if (depth > MAX_THREAD_DEPTH || budget[0] <= 0) {
      return Optional.empty();
    }
    GatePass probe = runGatePass(threaded.copy(), text);
    for (String include : probe.quoteIncludes) {
      if (budget[0] <= 0) {
        return Optional.empty();
      }
      Path candidate = resolveQuoteInclude(parent, includeDirs, include);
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
      if (isSystemCppHeader(include, candidate)) {
        Optional<String> error = cppErrorForCheck(threaded, headerText);
        if (error.isPresent()) {
          return error;
        }
      }
      GatePass header = runGatePass(threaded.copy(), headerText);
      replaceEnv(threaded, header.env);
      Path headerParent = candidate.toAbsolutePath().normalize().getParent();
      Optional<String> nested = firstHeaderCppError(threaded,
          headerParent == null ? parent : headerParent, headerText, includeDirs,
          visited, depth + 1, budget);
      if (nested.isPresent()) {
        return nested;
      }
    }
    return Optional.empty();
  }

  /** Lazily resolved GHC header dirs; see {@link #ghcHeaderDirsFrom}. */
  private static volatile List<Path> ghcHeaderDirsCache;

  /**
   * Note [PureTH MachDeps GHC header resolution]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The oracle CPP resolves {@code #include "MachDeps.h"} from the
   * installed GHC's own RTS include directory
   * ({@code <libdir>/<triple>/rts-<ver>/include}) with no user
   * {@code -I}; upstream testsuite files rely on that (T10245,
   * cgrun071..080, T12136, cas_int). The gate must therefore search
   * deterministic GHC header dirs after the includer dir and user
   * {@code -I} dirs, in this order: an explicit include dir
   * ({@code ghcjvm.ghc.include.dir} / {@code GHC_JVM_GHC_INCLUDE_DIR}),
   * a libdir ({@code ghcjvm.ghc.libdir} / {@code GHC_JVM_GHC_LIBDIR}),
   * then the tree under the configured/{@code PATH} {@code ghc}
   * binary (property {@code ghcjvm.ghc}, env {@code GHC}, then
   * {@code PATH}). Resolution is pure path arithmetic -- the gate
   * never spawns a subprocess, so {@code ResidentSourceWorker}
   * resolves identically to a cold CLI invocation -- and runs once
   * per JVM (cached), with directory scans sorted for determinism.
   * A known system header still not located defers to the frontend
   * (which resolves it authoritatively); unknown headers keep the
   * Slice 12 fail-closed missing-include refusal.
   */
  static synchronized List<Path> ghcHeaderDirs() {
    List<Path> cached = ghcHeaderDirsCache;
    if (cached != null) {
      return cached;
    }
    String includeDir = System.getProperty(GHC_INCLUDE_DIR_PROP);
    if (includeDir == null) {
      includeDir = System.getenv(GHC_INCLUDE_DIR_ENV);
    }
    String libdir = System.getProperty(GHC_LIBDIR_PROP);
    if (libdir == null) {
      libdir = System.getenv(GHC_LIBDIR_ENV);
    }
    String binary = System.getProperty(GHC_BINARY_PROP);
    if (binary == null) {
      binary = System.getenv("GHC");
    }
    if (binary == null) {
      binary = findOnPath("ghc");
    }
    List<Path> resolved = ghcHeaderDirsFrom(includeDir, libdir, binary);
    ghcHeaderDirsCache = resolved;
    return resolved;
  }

  /**
   * The deterministic GHC header dirs for explicit roots: the
   * include dir (path-separator split), every {@code include}
   * directory at bounded depth under the libdir, and every such
   * directory under the {@code ghc} binary's {@code lib} tree (its
   * install prefix is the binary's grandparent). Missing roots
   * contribute nothing. Pure and sorted; see the Note above.
   */
  static List<Path> ghcHeaderDirsFrom(String includeDir, String libdir, String ghcBinary) {
    Set<Path> dirs = new LinkedHashSet<>();
    if (includeDir != null) {
      for (String part : includeDir.split(java.util.regex.Pattern.quote(File.pathSeparator))) {
        if (!part.isEmpty()) {
          dirs.add(Path.of(part).toAbsolutePath().normalize());
        }
      }
    }
    if (libdir != null && !libdir.isEmpty()) {
      collectHeaderDirs(Path.of(libdir).toAbsolutePath().normalize(), dirs, 5);
    }
    if (ghcBinary != null && !ghcBinary.isEmpty()) {
      Path binary = Path.of(ghcBinary).toAbsolutePath().normalize();
      Path binDir = binary.getParent();
      Path prefix = binDir != null && binDir.getParent() != null
          ? binDir.getParent() : binDir;
      if (prefix != null) {
        collectHeaderDirs(prefix.resolve("lib"), dirs, 6);
      }
    }
    return List.copyOf(dirs);
  }

  /** Finds an executable by name on {@code PATH}, or {@code null}. */
  private static String findOnPath(String name) {
    String path = System.getenv("PATH");
    if (path == null) {
      return null;
    }
    for (String entry : path.split(java.util.regex.Pattern.quote(File.pathSeparator))) {
      if (entry.isEmpty()) {
        continue;
      }
      Path candidate = Path.of(entry).resolve(name);
      if (Files.isRegularFile(candidate)) {
        return candidate.toString();
      }
    }
    return null;
  }

  /** Collects {@code include} directories under a root, sorted, bounded. */
  private static void collectHeaderDirs(Path root, Set<Path> out, int depth) {
    if (root == null || depth < 0 || !Files.isDirectory(root)) {
      return;
    }
    List<Path> children = new ArrayList<>();
    try (var stream = Files.list(root)) {
      stream.forEach(children::add);
    } catch (IOException | RuntimeException e) {
      return;
    }
    children.sort(java.util.Comparator.comparing(Path::toString));
    for (Path child : children) {
      Path name = child.getFileName();
      if (name != null && name.toString().equals("include") && Files.isDirectory(child)) {
        out.add(child.normalize());
      } else if (Files.isDirectory(child)) {
        collectHeaderDirs(child, out, depth - 1);
      }
    }
  }

  /**
   * Whether the source carries any splice or quotation marker. A
   * quasi-quote {@code [name|...|]} counts as a marker as well, as
   * does a single-dollar {@code $name} splice (which carries no
   * parenthesis for the token table to see). A false positive only
   * costs a scan, never a wrong refusal.
   */
  public static boolean hasSpliceMarkers(String source) {
    Objects.requireNonNull(source, "source");
    for (String token : SPLICE_TOKENS) {
      if (source.contains(token)) {
        return true;
      }
    }
    if (hasDollarNameSplice(source)) {
      return true;
    }
    if (hasBareTopSplice(source)) {
      return true;
    }
    return findQuasiQuoter(source) != null;
  }

  /**
   * Whether the text carries a bare column-zero declaration splice:
   * a line holding only an identifier (dot-qualified segments
   * allowed), the {@code T24081} {@code Main.hs} shape. In valid
   * Haskell a column-zero bare identifier can only be a declaration
   * splice ({@code Q [Dec]} action), never a binding, signature, or
   * continuation. Runs on the CPP-expanded masked gate text for the
   * executable-splice verdict (comments and strings blank, so only
   * real code lines count); on raw text a false positive only costs
   * a scan. See the w272-s1b note in the class javadoc.
   */
  static boolean hasBareTopSplice(String text) {
    Objects.requireNonNull(text, "text");
    int n = text.length();
    int at = 0;
    while (at < n) {
      int stop = at;
      while (stop < n && text.charAt(stop) != '\n') {
        stop++;
      }
      if (isBareSpliceLine(text, at, stop)) {
        return true;
      }
      at = stop + 1;
    }
    return false;
  }

  /** Whether one line is exactly a (dot-qualified) column-zero name. */
  private static boolean isBareSpliceLine(String text, int at, int stop) {
    int k = at;
    if (k >= stop || !isSpliceNameStart(text.charAt(k))) {
      return false;
    }
    while (k < stop && isSpliceNameChar(text.charAt(k))) {
      k++;
    }
    while (k < stop && text.charAt(k) == '.') {
      k++;
      if (k >= stop || !isSpliceNameStart(text.charAt(k))) {
        return false;
      }
      while (k < stop && isSpliceNameChar(text.charAt(k))) {
        k++;
      }
    }
    while (k < stop && isBlank(text.charAt(k))) {
      k++;
    }
    return k == stop;
  }

  /**
   * Whether the source carries a single-dollar {@code $name} splice:
   * a {@code $} followed by a name-start character. {@code $(},
   * {@code $$(}, operator sections, and trailing {@code $} never
   * match, so only real splice positions mark the unit.
   */
  static boolean hasDollarNameSplice(String source) {
    Objects.requireNonNull(source, "source");
    for (int i = 0; i + 1 < source.length(); i++) {
      if (source.charAt(i) == '$' && isSpliceNameStart(source.charAt(i + 1))) {
        return true;
      }
    }
    return false;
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
   * B-B3: dependency tokens hoisted out of the per-source scan setup
   * (one shared list instead of a fresh two-element list per call).
   * The blanking verdicts are unchanged.
   */
  private static final List<String> DEP_TOKENS =
      List.of("qAddDependentFile", "addDependentFile");

  /**
   * Blanks sandboxed dependency registrations ({@code
   * qAddDependentFile} or the unqualified {@code addDependentFile}
   * applied to a string literal that stays inside the sandbox) with
   * spaces, preserving length so neighbors cannot fuse. Anything
   * else -- a non-literal argument, an out-of-sandbox path, or a
   * bare mention -- stays visible and fails closed through the
   * banned table. Runs on the unmasked source: the lexeme mask
   * blanks string quotes, so stripping after expansion could never
   * match (the Slice 6 regression Slice 13 repairs); the callers
   * strip first and expand over spaces. See Note [PureTH Slice 6
   * quasiquote directions and header defines] and See Note [PureTH
   * Slice 13 radix literals, short-circuit, and decl splices] in
   * {@code GhcJvm.Frontend.PureThSplice}.
   */
  static String stripSandboxedDeps(String source) {
    Objects.requireNonNull(source, "source");
    StringBuilder out = new StringBuilder(source.length());
    int i = 0;
    while (i < source.length()) {
      String hit = null;
      for (String token : DEP_TOKENS) {
        if (source.startsWith(token, i) && boundaryBefore(source, i)
            && boundaryAfter(source, i + token.length())) {
          hit = token;
          break;
        }
      }
      if (hit != null) {
        int end = blankedEnd(source, i + hit.length());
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
   * GhcJvm.Frontend.PureThSplice}). The scan runs over {@link
   * PureThQuoteMask#maskInertQuoteRegions}: quotation bodies and
   * declaration binders that can never execute at compile time never
   * count. Empty means the source is clean for hermetic splice
   * expansion.
   *
   * <p>Raw reading: splice markers never gate this method, so a
   * marker-free IO-heavy module still reports its banned tokens here.
   * The marker (and executable-position) admission decision lives in
   * {@link #evaluateSourceWithEnv}, which stays splice-scoped for the
   * gate verdict.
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
    // Raw scan: markers never gate this method. Marker-free IO-heavy
    // modules still report their banned tokens here; the marker (and
    // executable-position) decision lives in {@link #evaluateSourceWithEnv}.
    return scanImpurity(predefined, source, false);
  }

  /**
   * Shared impurity scan over the expanded, masked gate text.
   *
   * <p>When {@code spliceScoped} is false the banned-token table always
   * runs (the raw {@link #findImpurity} reading: tokens decide). When
   * true, banned tokens in runtime-only or quotation-data positions
   * never execute at compile time, so a unit with no executable splice
   * position skips the banned table outright while ill-scoped shapes,
   * unknown quasi-quoters, and live {@code #error}s still fail closed.
   * See Note [PureTH splice-scoped admission] in {@code
   * GhcJvm.Frontend.PureThSplice}.
   */
  private static Optional<ImpurityHit> scanImpurity(
      CppDefineEnv predefined, String source, boolean spliceScoped) {
    // Always expanded under the environment: the oracle applies
    // predefined and header macros to every file, whether or not the
    // file itself carries directives. With an empty environment this
    // agrees with the Slice 5 file-local reading verdict-for-verdict.
    // See Note [PureTH Slice 6 quasiquote directions and header
    // defines] in {@code GhcJvm.Frontend.PureThSplice}.
    // A live #error fails closed before the banned table runs; a
    // skipped #error never records. See Note [PureTH Slice 10 error
    // diagnostics, variadic macros, and quoted AST shapes].
    Optional<String> error = cppErrorForCheck(predefined, source);
    if (error.isPresent()) {
      return Optional.of(new ImpurityHit("CatCppError", "error",
          "live CPP stops the build (" + error.get() + ");"
              + " select a supported configuration or remove the directive instead"));
    }
    // Sandboxed dependency registrations blank on the unmasked source
    // first: the lexeme mask blanks string quotes, so stripping after
    // expansion could never match. See Note [PureTH Slice 13 radix
    // literals, short-circuit, and decl splices] in {@code
    // GhcJvm.Frontend.PureThSplice}.
    String gate = PureThQuoteMask.maskInertQuoteRegions(
        expandCppForGate(predefined, stripSandboxedDeps(source)));
    if (!spliceScoped || hasExecutableSplice(gate)) {
      for (BannedToken banned : BANNED_TOKENS) {
        if (tokenHit(banned.token(), gate)) {
          return Optional.of(
              new ImpurityHit(banned.category(), banned.token(), banned.remediation()));
        }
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
   * Whether the masked gate text carries a compile-time splice
   * position: an untyped {@code $(...)} or typed {@code $$(...)}
   * splice, a single-dollar {@code $name} splice (nested ones
   * execute while elaborating the enclosing quotation, so every
   * depth counts), a top-level {@code do} line, which the oracle
   * parses as a declaration splice, or a bare column-zero
   * identifier line (the {@code T24081} declaration-splice shape).
   * Bracket quotations on their own
   * are data, and quasi-quoters need no clause here: an unknown one
   * fails closed in the quoter check first, while a blessed one
   * executes nothing the banned table polices. Runs on the masked
   * gate text, where strings, comments, and quotation bodies are
   * already blank and newlines are preserved, so only real code
   * positions count. See Note [PureTH splice-scoped admission] in
   * {@code GhcJvm.Frontend.PureThSplice}.
   */
  static boolean hasExecutableSplice(String maskedGate) {
    Objects.requireNonNull(maskedGate, "maskedGate");
    if (hasBareTopSplice(maskedGate)) {
      return true;
    }
    int n = maskedGate.length();
    for (int i = 0; i < n; i++) {
      char c = maskedGate.charAt(i);
      if (c == '$' && i + 1 < n) {
        char d = maskedGate.charAt(i + 1);
        if (d == '(') {
          return true;
        }
        if (d == '$' && i + 2 < n && maskedGate.charAt(i + 2) == '(') {
          return true;
        }
        if (isSpliceNameStart(d)) {
          return true;
        }
      }
      if (c == 'd' && (i == 0 || maskedGate.charAt(i - 1) == '\n')
          && maskedGate.startsWith("do", i)
          && (i + 2 >= n || !isTokenChar(maskedGate.charAt(i + 2)))) {
        return true;
      }
    }
    return false;
  }

  /** First character of a single-dollar splice name. */
  private static boolean isSpliceNameStart(char c) {
    return (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c == '_';
  }

  /** Continuation character of a splice name. */
  private static boolean isSpliceNameChar(char c) {
    return isSpliceNameStart(c) || (c >= '0' && c <= '9') || c == '\'';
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
    // B-B3 single-pass closer scan: one lastIndexOf replaces the
    // per-opener substring copy plus rescan (quadratic on opener-heavy
    // sources). `contains` past an offset holds exactly when the last
    // closer sits at or past that offset, so every verdict is unchanged.
    int lastCloser = source.lastIndexOf("|]");
    for (int i = 0; i < source.length(); i++) {
      if (source.charAt(i) != '[') {
        continue;
      }
      int j = i + 1;
      if (j < source.length() && source.charAt(j) == '|') {
        if (j + 1 > lastCloser) {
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
            && k + 1 > lastCloser) {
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
    // B-B3 single pass: one scan counts both typed shapes and records
    // their presence, replacing two full countToken scans plus two
    // contains rescans. The verdict is unchanged: either shape twice,
    // or both shapes at least once. (Neither token self-overlaps, so a
    // match always advances past it exactly like countToken does.)
    int brackets = 0;
    int splices = 0;
    boolean seenBracket = false;
    boolean seenSplice = false;
    int i = 0;
    while (i < source.length()) {
      if (source.startsWith("[||", i)) {
        brackets++;
        seenBracket = true;
        if (brackets >= 2) {
          return true;
        }
        i += 3;
      } else if (source.startsWith("$$(", i)) {
        splices++;
        seenSplice = true;
        if (splices >= 2) {
          return true;
        }
        i += 3;
      } else {
        i++;
      }
    }
    return seenBracket && seenSplice;
  }

  /**
   * Whether the source carries a closed {@code [p| ... |]} pattern
   * quote: the {@code [p|} opener with a later {@code |]} closer.
   * Already splice-marked by the Slice 3 token table, so the verdict
   * stays with {@link #findImpurity}; an unclosed {@code [p|} stays
   * ill-scoped. A false positive only ever costs a scan, never a
   * wrong refusal. Mirrors the Haskell {@code hasPatSplice}. See
   * Note [PureTH Slice 14 stringification, blue paint, and pattern
   * splices] in {@code GhcJvm.Frontend.PureThSplice}.
   */
  public static boolean hasPatSplice(String source) {
    Objects.requireNonNull(source, "source");
    // B-B3 single-pass closer scan, mirroring hasUnclosedQuasi: one
    // lastIndexOf replaces the per-opener substring copy plus rescan.
    int lastCloser = source.lastIndexOf("|]");
    for (int i = 0; i + 2 < source.length(); i++) {
      if (source.charAt(i) == '['
          && source.charAt(i + 1) == 'p'
          && source.charAt(i + 2) == '|') {
        if (i + 3 <= lastCloser) {
          return true;
        }
      }
    }
    return false;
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
    // C system headers carry no Haskell splice: CPP hygiene only, so
    // C comment/identifier words never reach the banned table.
    // See Note [PureTH system C header CPP hygiene (w274)].
    if (isSystemCppHeaderLabel(moduleName)) {
      return cppHygieneRefusal(moduleName, source, predefined, via);
    }
    if (!hasSpliceMarkers(source)) {
      return Optional.empty();
    }
    // Splice-scoped gate verdict: quotation-data or runtime-only units
    // with no executable splice position admit (the banned table stays
    // silent), while ill-scoped shapes, unknown quasi-quoters, and live
    // #errors still fail closed. See Note [PureTH splice-scoped
    // admission] in {@code GhcJvm.Frontend.PureThSplice}.
    Optional<ImpurityHit> hit = scanImpurity(predefined, source, true);
    if (hit.isEmpty()) {
      return Optional.empty();
    }
    ImpurityHit found = hit.get();
    return Optional.of(new HookRefusal("beforeFrontend",
        "pureth: module " + moduleName + " refused [" + found.category() + "] "
            + found.symbol() + " -- " + found.remediation() + via + " (no iserv)"));
  }

  /** Value flags inside a unit file whose next word is never a target. */
  private static final java.util.Set<String> UNIT_VALUE_FLAGS = java.util.Set.of(
      "-this-unit-id", "-this-package-name", "-package-id", "-package",
      "-working-dir", "-hidden-module", "-reexported-module", "-outputdir",
      "-o", "-main-is");

  /** Bounds for unit-file classification (termination, never a pass). */
  private static final int MAX_UNIT_FILE_BYTES = 65536;
  private static final int MAX_UNIT_TARGETS = 64;

  /**
   * See Note [W271 unit-file target classification]: for every
   * ``-unit @<file>`` pair (space or ``=`` form) in the request's
   * extra frontend args, read the unit file relative to the
   * invocation directory (relative, traversal-free paths only;
   * unreadable/oversized files pass for the frontend to diagnose),
   * take the file's last ``-working-dir`` as its scope, and classify
   * each target word that resolves to a readable source there.
   */
  static Optional<HookRefusal> classifyUnitFileTargets(
      FrontendStageContext context, CppDefineEnv predefined) {
    Objects.requireNonNull(context, "context");
    Objects.requireNonNull(predefined, "predefined");
    List<String> args = context.request().extraFrontendArgs();
    Path cwd = context.request().invocationCwd();
    for (int i = 0; i < args.size(); i++) {
      String rel = null;
      if ("-unit".equals(args.get(i)) && i + 1 < args.size()
          && args.get(i + 1).startsWith("@")) {
        rel = args.get(i + 1).substring(1);
        i++;
      } else if (args.get(i).startsWith("-unit=@")) {
        rel = args.get(i).substring("-unit=@".length());
      }
      if (rel == null || rel.isEmpty()) {
        continue;
      }
      Optional<HookRefusal> refused =
          classifyOneUnitFile(cwd, rel, predefined);
      if (refused.isPresent()) {
        return refused;
      }
    }
    return Optional.empty();
  }

  /** Classifies the targets of one ``-unit @<rel>`` file; see above. */
  static Optional<HookRefusal> classifyOneUnitFile(
      Path cwd, String rel, CppDefineEnv predefined) {
    Path unitPath = Path.of(rel);
    if (unitPath.isAbsolute()) {
      return Optional.empty();
    }
    for (Path part : unitPath) {
      String name = part.toString();
      if (name.isEmpty() || name.equals("..")) {
        return Optional.empty();
      }
    }
    String text;
    try {
      if (Files.size(cwd.resolve(unitPath)) > MAX_UNIT_FILE_BYTES) {
        return Optional.empty();
      }
      text = Files.readString(cwd.resolve(unitPath), StandardCharsets.UTF_8);
    } catch (IOException | RuntimeException e) {
      return Optional.empty();
    }
    List<String> words = new ArrayList<>();
    for (String word : text.split("\\s+")) {
      if (!word.isEmpty()) {
        words.add(word.replace("\"", ""));
      }
    }
    // Note [W273 unit -i dirs, boot siblings, renaming words]
    // ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    // ``multipleHomeUnits_loop`` names ``Loop Loop1`` under
    // ``-i./loop`` with a ``Loop.hs-boot`` beside ``Loop.hs``, and
    // ghcApi-style rows carry ``-package ghc (Mod as Prelude)``
    // renaming reexports. Pre-scan the unit's ``-i`` dirs (split,
    // joined, ``=``; a bare ``-i`` before another flag is the
    // invocation dir, already a candidate) so bare module targets
    // resolve where the oracle finds them; classify a resolved
    // target's ``.hs-boot`` sibling too; never treat renaming
    // syntax (``(``, ``as``, ``)``-led words) as a target.
    List<Path> unitDirs = new ArrayList<>();
    for (int i = 0; i < words.size(); i++) {
      String word = words.get(i);
      if ("-i".equals(word) && i + 1 < words.size()
          && !words.get(i + 1).startsWith("-")) {
        unitDirs.add(cwd.resolve(words.get(++i)));
      } else if (word.startsWith("-i=") && word.length() > 3) {
        unitDirs.add(cwd.resolve(word.substring(3)));
      } else if (word.startsWith("-i") && word.length() > 2
          && !word.startsWith("-ignore") && !word.startsWith("-include")) {
        unitDirs.add(cwd.resolve(word.substring(2)));
      }
    }
    Path workDir = cwd;
    boolean skipNext = false;
    int classified = 0;
    for (int i = 0; i < words.size(); i++) {
      String word = words.get(i);
      if (skipNext) {
        skipNext = false;
        continue;
      }
      if ("-working-dir".equals(word) && i + 1 < words.size()) {
        workDir = cwd.resolve(words.get(i + 1));
        skipNext = true;
        continue;
      }
      if (word.startsWith("-working-dir=")) {
        workDir = cwd.resolve(word.substring("-working-dir=".length()));
        continue;
      }
      if ("-i".equals(word) && i + 1 < words.size()
          && !words.get(i + 1).startsWith("-")) {
        skipNext = true;
        continue;
      }
      if (UNIT_VALUE_FLAGS.contains(word)) {
        skipNext = true;
        continue;
      }
      if (word.startsWith("(") || word.equals("as") || word.endsWith(")")) {
        continue;
      }
      if (word.startsWith("-") || classified >= MAX_UNIT_TARGETS) {
        continue;
      }
      classified++;
      Optional<HookRefusal> refused = classifyUnitTarget(
          cwd, workDir, word, unitDirs, predefined);
      if (refused.isPresent()) {
        return refused;
      }
    }
    return Optional.empty();
  }

  /** Classifies one unit-file target word under its working-dir scope. */
  static Optional<HookRefusal> classifyUnitTarget(
      Path cwd, Path workDir, String target, List<Path> unitDirs,
      CppDefineEnv predefined) {
    String rel = target.endsWith(".hs")
        ? target : target.replace('.', '/') + ".hs";
    List<Path> candidates = new ArrayList<>();
    candidates.add(workDir.resolve(rel));
    candidates.add(cwd.resolve(rel));
    for (Path dir : unitDirs) {
      candidates.add(dir.resolve(rel));
    }
    for (Path candidate : candidates) {
      String depText;
      try {
        depText = Files.readString(candidate, StandardCharsets.UTF_8);
      } catch (IOException | RuntimeException e) {
        continue;
      }
      Optional<HookRefusal> refused = evaluateSourceWithEnv(
          moduleNameOf(target), depText, predefined, " (via -unit @file)");
      if (refused.isPresent()) {
        return refused;
      }
      // See Note [W273 unit -i dirs, boot siblings, renaming words]:
      // a ``.hs-boot`` sibling compiles in the same unit (the loop
      // shape), so classify it under the same gate.
      try {
        String bootText = Files.readString(
            Path.of(candidate.toString() + "-boot"), StandardCharsets.UTF_8);
        return evaluateSourceWithEnv(
            moduleNameOf(target), bootText, predefined, " (via -unit @file)");
      } catch (IOException | RuntimeException e) {
        return Optional.empty();
      }
    }
    return Optional.empty();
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
    Optional<Boolean> decision = purethDecision(context.request().extraFrontendArgs());
    if (decision.isEmpty()) {
      return Optional.of(new HookRefusal("beforeFrontend",
          "pureth: " + PURETH_ENV_VAR + "=" + System.getenv(PURETH_ENV_VAR)
              + " unrecognized: expected 0/1, true/false, yes/no, or on/off (no iserv)"));
    }
    if (!decision.get()) {
      return Optional.empty();
    }
    // As documented in the "Bare multimod tops resolve like GHC targets"
    // note in {@code SourceCompile}: a bare module top (the `ghc --make`
    // shape) names no file itself, so the gate reads through the
    // single shared resolution rule. A bare top that resolves
    // classifies exactly like its spelled file; an unresolvable
    // spelling still passes here -- the frontend owns the
    // missing-file diagnostic, exactly as before. The caller
    // spelling stays the attribution and include-dir identity
    // below, so suffixed builds observe byte-identical behavior.
    Path spelled = context.request().invocationCwd()
        .resolve(context.request().sourceSpelling());
    Path resolved = SourceDriver.resolveSourceOperand(
        context.request().invocationCwd(), context.request().sourceSpelling());
    Path source = resolved != null ? resolved : spelled;
    String text;
    try {
      text = Files.readString(source, StandardCharsets.UTF_8);
    } catch (IOException | RuntimeException e) {
      // Note [W271 unit-file target classification]: a multi-home-unit
      // request spells only a dummy/absent top source -- the real
      // targets live in its ``-unit @<file>`` units (each scoped by
      // that file's ``-working-dir``). Classify those targets under
      // the same gate instead of passing the whole request ungated;
      // unreadable unit files/targets still pass (the frontend owns
      // the genuine diagnostic, exactly like an unreadable top).
      return classifyUnitFileTargets(context, definedFromFlags(
          context.request().extraFrontendArgs()));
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
    Path topParent = spelled.toAbsolutePath().normalize().getParent();
    List<Path> topIncludeDirs = new ArrayList<>();
    if (topParent != null) {
      topIncludeDirs.add(topParent);
    }
    topIncludeDirs.addAll(
        includeDirsFromFlags(extraArgs, context.request().invocationCwd()));
    topIncludeDirs.addAll(ghcHeaderDirs());
    Optional<HookRefusal> threadedTop = evaluateFileWithHeaders(
        topModule, spelled, text, predefined, topIncludeDirs, "");
    if (threadedTop.isPresent()) {
      return threadedTop;
    }
    return checkSiblingSources(context, spelled, text, predefined, topModule);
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
    includeDirs.addAll(ghcHeaderDirs());
    // w272-s1b: a bare-splice top splices sibling Q-actions into
    // itself, so siblings scan raw; decided on the CPP-expanded
    // masked top gate text, exactly like the executable verdict.
    boolean bareTop = hasBareTopSplice(PureThQuoteMask.maskInertQuoteRegions(
        expandCppForGate(predefined, stripSandboxedDeps(topText))));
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
          " (via " + topModule + ")", bareTop);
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
    threaded.funcs.clear();
    threaded.funcs.putAll(folded.funcs);
    for (String name : folded.order) {
      if (!threaded.order.contains(name)) {
        threaded.order.add(name);
      }
    }
  }

  /**
   * Resolves an include against the include dirs, in order, then
   * the GHC header dirs. See Note [PureTH MachDeps GHC header
   * resolution].
   */
  private static Path resolveInclude(List<Path> includeDirs, String include) {
    for (Path dir : includeDirs) {
      Path candidate = dir.resolve(include).toAbsolutePath().normalize();
      if (Files.isRegularFile(candidate)) {
        return candidate;
      }
    }
    for (Path dir : ghcHeaderDirs()) {
      Path candidate = dir.resolve(include).toAbsolutePath().normalize();
      if (Files.isRegularFile(candidate)) {
        return candidate;
      }
    }
    return null;
  }

  /**
   * Resolves a quote-include across the includer's directory first
   * and the {@code -I} search dirs after, in order. Quote spellings
   * name project-local headers; angle system headers never reach
   * here. See Note [PureTH Slice 12 include DAGs, VA-ANSI rendering,
   * and reify descriptors] in {@code
   * GhcJvm.Frontend.PureThSplice}.
   */
  private static Path resolveQuoteInclude(
      Path includerDir, List<Path> includeDirs, String include) {
    List<Path> search = new ArrayList<>();
    if (includerDir != null) {
      search.add(includerDir);
    }
    search.addAll(includeDirs);
    search.addAll(ghcHeaderDirs());
    for (Path dir : search) {
      Path candidate = dir.resolve(include).toAbsolutePath().normalize();
      if (Files.isRegularFile(candidate)) {
        return candidate;
      }
    }
    return null;
  }

  /**
   * The first quote-include graph error for one file, in
   * deterministic source-order walk: {@code missing include "t"
   * (included from "s")} when a live quote-include resolves against
   * neither the includer's directory nor the {@code -I} search dirs,
   * {@code cyclic include "a" -> "b" -> "a"} when the resolved files
   * close a cycle. Empty when the graph resolves cleanly. Unreadable
   * headers pass (the frontend owns the genuine missing-file
   * diagnostic); angle includes never enter the walk (system headers
   * stay out of the sandbox). Bounded by {@link
   * #MAX_THREADED_HEADERS} files and {@link #MAX_THREAD_DEPTH}
   * nesting, exactly like {@link #threadHeaderDefines}: exhaustion
   * stops the walk, never the build. See Note [PureTH Slice 12
   * include DAGs, VA-ANSI rendering, and reify descriptors] in {@code
   * GhcJvm.Frontend.PureThSplice}.
   */
  static Optional<String> includeGraphError(
      String label, Path file, String text, CppDefineEnv predefined, List<Path> includeDirs) {
    Objects.requireNonNull(label, "label");
    Objects.requireNonNull(file, "file");
    Objects.requireNonNull(text, "text");
    Objects.requireNonNull(predefined, "predefined");
    Objects.requireNonNull(includeDirs, "includeDirs");
    Path parent = file.toAbsolutePath().normalize().getParent();
    return walkQuoteGraph(label, parent, text, predefined.copy(), includeDirs,
        new ArrayList<>(), new ArrayList<>(), new LinkedHashSet<>(), 0, new int[] {MAX_THREADED_HEADERS});
  }

  /** Walks one file's live quote-includes depth-first, in source order. */
  private static Optional<String> walkQuoteGraph(
      String label, Path dir, String text, CppDefineEnv threaded, List<Path> includeDirs,
      List<String> path, List<String> display, Set<String> done, int depth, int[] budget) {
    if (depth > MAX_THREAD_DEPTH || budget[0] <= 0) {
      return Optional.empty();
    }
    GatePass probe = runGatePass(threaded.copy(), text);
    for (String include : probe.quoteIncludes) {
      Path candidate = resolveQuoteInclude(dir, includeDirs, include);
      if (candidate == null) {
        if (isGhcSystemHeader(include)) {
          // Known GHC/RTS system header the oracle resolves from its
          // own include dir: defer to the frontend like an angle
          // include instead of failing closed. See Note [PureTH
          // MachDeps GHC header resolution].
          continue;
        }
        return Optional.of(
            "missing include \"" + include + "\" (included from \"" + label + "\")");
      }
      String key = candidate.toString();
      int at = path.indexOf(key);
      if (at >= 0) {
        StringBuilder cycle = new StringBuilder("cyclic include ");
        for (int i = at; i < display.size(); i++) {
          cycle.append('"').append(display.get(i)).append("\" -> ");
        }
        cycle.append('"').append(include).append('"');
        return Optional.of(cycle.toString());
      }
      if (!done.add(key)) {
        continue;
      }
      if (budget[0] <= 0) {
        return Optional.empty();
      }
      budget[0]--;
      String headerText;
      try {
        headerText = Files.readString(candidate, StandardCharsets.UTF_8);
      } catch (IOException | RuntimeException e) {
        continue;
      }
      GatePass header = runGatePass(threaded.copy(), headerText);
      replaceEnv(threaded, header.env);
      path.add(key);
      display.add(include);
      Path childDir = candidate.getParent();
      Optional<String> nested = walkQuoteGraph(include, childDir == null ? dir : childDir,
          headerText, threaded, includeDirs, path, display, done, depth + 1, budget);
      path.remove(path.size() - 1);
      display.remove(display.size() - 1);
      if (nested.isPresent()) {
        return nested;
      }
    }
    return Optional.empty();
  }

  /**
   * Classifies one file's text under its header-threaded environment:
   * the same verdict the including compilation unit carries, with
   * the caller's attribution. A missing or cyclic quote-include fails
   * closed under {@code CatCppError} before the impurity scan (the
   * oracle cannot compile past it either); unreadable state is
   * impossible here (the text is already in hand). Only the verdict
   * is computed.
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
    return evaluateFileWithHeaders(label, file, text, predefined, includeDirs, via, false);
  }

  /**
   * {@link #evaluateFileWithHeaders} with an explicit scan mode. When
   * {@code rawScan} holds, the banned table runs over the whole unit
   * (no splice-marker or executable-splice scoping): used for
   * siblings of a bare-splice top, whose Q-actions execute while
   * elaborating the top unit (w272-s1b, the {@code T24081} shape).
   */
  static Optional<HookRefusal> evaluateFileWithHeaders(
      String label,
      Path file,
      String text,
      CppDefineEnv predefined,
      List<Path> includeDirs,
      String via,
      boolean rawScan) {
    Objects.requireNonNull(label, "label");
    Objects.requireNonNull(file, "file");
    Objects.requireNonNull(text, "text");
    Objects.requireNonNull(predefined, "predefined");
    Objects.requireNonNull(includeDirs, "includeDirs");
    Objects.requireNonNull(via, "via");
    Optional<String> graphError = includeGraphError(label, file, text, predefined, includeDirs);
    if (graphError.isPresent()) {
      return Optional.of(new HookRefusal("beforeFrontend",
          "pureth: module " + label + " refused [CatCppError] error -- "
              + "live CPP stops the build (" + graphError.get() + ");"
              + " select a supported configuration or remove the directive instead"
              + via + " (no iserv)"));
    }
    Path parent = file.toAbsolutePath().normalize().getParent();
    CppDefineEnv threaded =
        parent == null
            ? predefined.copy()
            : threadHeaderDefines(predefined, parent, text, includeDirs);
    // C system headers (the MachDeps.h -> ghcautoconf.h sibling shape):
    // CPP hygiene only, in either scan mode -- the banned table never
    // runs over C comments, identifiers, or #define lines. See Note
    // [PureTH system C header CPP hygiene (w274)].
    if (isSystemCppHeader(label, file)) {
      return cppHygieneRefusal(label, text, threaded, via);
    }
    // CPP hygiene of transitively included C headers, in include
    // order under the environment threaded from the predefined
    // defines: a live #error in an included header stops the oracle
    // too. Missing/cyclic edges already refused above.
    if (parent != null) {
      Optional<String> headerError = firstHeaderCppError(predefined.copy(), parent, text,
          includeDirs, new LinkedHashSet<>(), 0, new int[] {MAX_THREADED_HEADERS});
      if (headerError.isPresent()) {
        return Optional.of(new HookRefusal("beforeFrontend",
            "pureth: module " + label + " refused [CatCppError] error -- "
                + "live CPP stops the build (" + headerError.get() + ");"
                + " select a supported configuration or remove the directive instead"
                + via + " (no iserv)"));
      }
    }
    if (!rawScan) {
      return evaluateSourceWithEnv(label, text, threaded, via);
    }
    Optional<ImpurityHit> hit = scanImpurity(threaded, text, false);
    if (hit.isEmpty()) {
      return Optional.empty();
    }
    ImpurityHit found = hit.get();
    return Optional.of(new HookRefusal("beforeFrontend",
        "pureth: module " + label + " refused [" + found.category() + "] "
            + found.symbol() + " -- " + found.remediation() + via + " (no iserv)"));
  }

  /**
   * The deterministic multi-unit splice cache key: the owning module
   * name, the sorted define environment ({@code -D} flags plus
   * threaded header defines), and the gate text, separated by NUL
   * characters with trailing newlines stripped. Object-like pairs
   * render {@code name=body;}, function-like pairs render {@code
   * name(p1,p2)=body;} (body-less flag functions render {@code
   * name=<fn>;}). The same triple always renders the same key;
   * different modules never share one; define order never matters.
   * See Note [PureTH Slice 7 typed chains, fixity, and unit keys]
   * and See Note [PureTH Slice 9 function-like CPP, elif chains, and
   * staged reification] in {@code GhcJvm.Frontend.PureThSplice}.
   */
  public static String unitCacheKey(
      String moduleName, CppDefineEnv predefined, String source) {
    Objects.requireNonNull(moduleName, "moduleName");
    Objects.requireNonNull(predefined, "predefined");
    Objects.requireNonNull(source, "source");
    Set<String> names = new LinkedHashSet<>();
    names.addAll(predefined.objects.keySet());
    names.addAll(predefined.functionLike);
    names.addAll(predefined.funcs.keySet());
    List<String> sorted = new ArrayList<>(names);
    sorted.sort(String::compareTo);
    StringBuilder defines = new StringBuilder();
    for (String name : sorted) {
      if (predefined.objects.containsKey(name)) {
        defines.append(name).append('=').append(predefined.objects.get(name)).append(';');
      } else if (predefined.funcs.containsKey(name)) {
        FuncMacro func = predefined.funcs.get(name);
        defines.append(name).append('(').append(String.join(",", func.params()))
            .append(")=").append(func.body()).append(';');
      } else {
        defines.append(name).append("=<fn>;");
      }
    }
    String gate = stripKeyNewlines(expandCppForGate(predefined, source));
    return moduleName + '\0' + defines.toString() + '\0' + gate;
  }

  /**
   * Lexically normalizes an include name: collapses {@code .}
   * segments, resolves {@code ..} against the nearest cancellable
   * prefix (a leading {@code ..} that would escape the root stays
   * put, so normalization can never name a parent it was not given),
   * squeezes duplicate slashes, and drops a trailing slash. Absolute
   * and relative spellings stay in their own lane. Mirrors the
   * Haskell {@code normalizeIncludePath}. See Note [PureTH Slice 12
   * include DAGs, VA-ANSI rendering, and reify descriptors] in {@code
   * GhcJvm.Frontend.PureThSplice}.
   */
  static String normalizeIncludePath(String path) {
    Objects.requireNonNull(path, "path");
    boolean absolute = path.startsWith("/");
    List<String> segs = new ArrayList<>();
    int start = 0;
    for (int i = 0; i <= path.length(); i++) {
      if (i == path.length() || path.charAt(i) == '/') {
        segs.add(path.substring(start, i));
        start = i + 1;
      }
    }
    List<String> norm = new ArrayList<>();
    for (String seg : segs) {
      if (seg.isEmpty() || seg.equals(".")) {
        continue;
      } else if (seg.equals("..")) {
        if (!norm.isEmpty() && !norm.get(norm.size() - 1).equals("..")) {
          norm.remove(norm.size() - 1);
        } else {
          norm.add("..");
        }
      } else {
        norm.add(seg);
      }
    }
    if (norm.isEmpty()) {
      return absolute ? "/" : "";
    }
    String joined = String.join("/", norm);
    return absolute ? "/" + joined : joined;
  }

  /**
   * The 64-bit FNV-1a digest of the UTF-8 bytes as sixteen lowercase
   * hex digits: the content hash {@link #unitCacheKeyIncludes} folds
   * into the multi-unit splice cache key. Mirrors the Haskell {@code
   * fnv1aHash}. See Note [PureTH Slice 12 include DAGs, VA-ANSI
   * rendering, and reify descriptors] in {@code
   * GhcJvm.Frontend.PureThSplice}.
   */
  static String fnv1aHash(String text) {
    Objects.requireNonNull(text, "text");
    byte[] bytes = text.getBytes(StandardCharsets.UTF_8);
    long hash = 0xcbf29ce484222325L;
    for (byte b : bytes) {
      hash ^= (b & 0xFFL);
      hash *= 0x100000001b3L;
    }
    String hex = Long.toHexString(hash);
    StringBuilder padded = new StringBuilder(16);
    for (int i = hex.length(); i < 16; i++) {
      padded.append('0');
    }
    return padded.append(hex).toString();
  }

  /** One include-graph walk: the order, or the first missing/cycle error. */
  private record DepWalk(List<String> order, String error) {}

  /**
   * Orders an include graph deterministically: depth-first from the
   * roots in input order, dependencies before dependents. Every name
   * normalizes through {@link #normalizeIncludePath} first, so
   * spellings that name one file visit once. Empty when a normalized
   * edge target has no entry (see {@link #includeDepError}) or a back
   * edge closes a cycle. Mirrors the Haskell {@code includeDepOrder}.
   * See Note [PureTH Slice 12 include DAGs, VA-ANSI rendering, and
   * reify descriptors] in {@code GhcJvm.Frontend.PureThSplice}.
   */
  static Optional<List<String>> includeDepOrder(Map<String, List<String>> graph) {
    Objects.requireNonNull(graph, "graph");
    DepWalk walked = walkDepGraph(normalizeDepGraph(graph));
    if (walked.error() != null) {
      return Optional.empty();
    }
    return Optional.of(List.copyOf(walked.order()));
  }

  /**
   * The first include-graph error in deterministic walk order: {@code
   * missing include "t" (included from "s")} for a normalized edge
   * target with no entry, {@code cyclic include "a" -> "b" -> "a"}
   * for a back edge. Empty when the graph orders cleanly. Mirrors the
   * Haskell {@code includeDepOrder} {@code Left} projection. See Note
   * [PureTH Slice 12 include DAGs, VA-ANSI rendering, and reify
   * descriptors] in {@code GhcJvm.Frontend.PureThSplice}.
   */
  static Optional<String> includeDepError(Map<String, List<String>> graph) {
    Objects.requireNonNull(graph, "graph");
    return Optional.ofNullable(walkDepGraph(normalizeDepGraph(graph)).error());
  }

  /** Normalizes graph keys and edges, first spelling wins on collision. */
  private static Map<String, List<String>> normalizeDepGraph(Map<String, List<String>> graph) {
    Map<String, List<String>> norm = new LinkedHashMap<>();
    for (Map.Entry<String, List<String>> entry : graph.entrySet()) {
      String key = normalizeIncludePath(entry.getKey());
      List<String> deps = new ArrayList<>(entry.getValue().size());
      for (String dep : entry.getValue()) {
        deps.add(normalizeIncludePath(dep));
      }
      norm.putIfAbsent(key, List.copyOf(deps));
    }
    return norm;
  }

  /** Depth-first walk over a normalized graph: the order or the first error. */
  private static DepWalk walkDepGraph(Map<String, List<String>> norm) {
    List<String> order = new ArrayList<>();
    for (String root : norm.keySet()) {
      String error = visitDepNode(norm, new ArrayList<>(), order, root);
      if (error != null) {
        return new DepWalk(List.of(), error);
      }
    }
    return new DepWalk(List.copyOf(order), null);
  }

  /** Visits one node: null when it orders, otherwise the missing/cycle error. */
  private static String visitDepNode(
      Map<String, List<String>> norm, List<String> path, List<String> order, String node) {
    if (!norm.containsKey(node)) {
      if (path.isEmpty()) {
        order.add(node);
        return null;
      }
      return "missing include \"" + node + "\" (included from \""
          + path.get(path.size() - 1) + "\")";
    }
    if (order.contains(node)) {
      return null;
    }
    int at = path.indexOf(node);
    if (at >= 0) {
      StringBuilder cycle = new StringBuilder("cyclic include ");
      for (int i = at; i < path.size(); i++) {
        cycle.append('"').append(path.get(i)).append("\" -> ");
      }
      cycle.append('"').append(node).append('"');
      return cycle.toString();
    }
    path.add(node);
    for (String dep : norm.get(node)) {
      String error = visitDepNode(norm, path, order, dep);
      if (error != null) {
        return error;
      }
    }
    path.remove(path.size() - 1);
    order.add(node);
    return null;
  }

  /**
   * The deterministic multi-unit splice cache key over transitive
   * {@code #include} contents: the owning module name, the sorted
   * define environment, the {@code name=hash;} pairs of the transitive
   * headers sorted by normalized header name, and the gate text,
   * separated by NUL characters with trailing newlines stripped. A
   * header edit always splits the cache; a rename that normalizes
   * equal never does. {@code headers} carries {@code [name,
   * content]} pairs in any order. Mirrors the Haskell {@code
   * unitCacheKeyIncludes}. See Note [PureTH Slice 12 include DAGs,
   * VA-ANSI rendering, and reify descriptors] in {@code
   * GhcJvm.Frontend.PureThSplice}.
   */
  public static String unitCacheKeyIncludes(
      String moduleName, CppDefineEnv predefined, List<String[]> headers, String source) {
    Objects.requireNonNull(moduleName, "moduleName");
    Objects.requireNonNull(predefined, "predefined");
    Objects.requireNonNull(headers, "headers");
    Objects.requireNonNull(source, "source");
    Map<String, String> hashed = new LinkedHashMap<>();
    for (String[] header : headers) {
      String name = normalizeIncludePath(header[0]);
      hashed.putIfAbsent(name, name + "=" + fnv1aHash(header[1]) + ";");
    }
    List<String> names = new ArrayList<>(hashed.keySet());
    names.sort(String::compareTo);
    StringBuilder rendered = new StringBuilder();
    for (String name : names) {
      rendered.append(hashed.get(name));
    }
    String defines = renderDefines(predefined);
    String gate = stripKeyNewlines(expandCppForGate(predefined, source));
    return moduleName + '\0' + defines + '\0' + rendered.toString() + '\0' + gate;
  }

  /** Renders the sorted define environment for the cache key. */
  private static String renderDefines(CppDefineEnv predefined) {
    Set<String> names = new LinkedHashSet<>();
    names.addAll(predefined.objects.keySet());
    names.addAll(predefined.functionLike);
    names.addAll(predefined.funcs.keySet());
    List<String> sorted = new ArrayList<>(names);
    sorted.sort(String::compareTo);
    StringBuilder defines = new StringBuilder();
    for (String name : sorted) {
      if (predefined.objects.containsKey(name)) {
        defines.append(name).append('=').append(predefined.objects.get(name)).append(';');
      } else if (predefined.funcs.containsKey(name)) {
        FuncMacro func = predefined.funcs.get(name);
        defines.append(name).append('(').append(String.join(",", func.params()))
            .append(")=").append(func.body()).append(';');
      } else {
        defines.append(name).append("=<fn>;");
      }
    }
    return defines.toString();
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
   * Multi-stage queries covered by Slice 9, for the check harness.
   * The returned list is a copy; mutating it never affects the gate.
   * See Note [PureTH Slice 9 function-like CPP, elif chains, and staged reification].
   */
  static List<String> pureChainQueriesForCheck() {
    return List.copyOf(PURE_CHAIN_QUERIES);
  }

  /**
   * Quoted-AST queries covered by Slice 10, for the check harness.
   * The returned list is a copy; mutating it never affects the gate.
   * See Note [PureTH Slice 10 error diagnostics, variadic macros, and
   * quoted AST shapes].
   */
  static List<String> pureQuoteReifyForCheck() {
    return List.copyOf(PURE_QUOTE_REIFY);
  }

  /**
   * Typed-quotation queries covered by Slice 11, for the check
   * harness. The returned list is a copy; mutating it never affects
   * the gate. See Note [PureTH Slice 11 comment-aware CPP, token
   * pasting, and expansion budgets] in {@code
   * GhcJvm.Frontend.PureThSplice}.
   */
  static List<String> pureTypedQueriesForCheck() {
    return List.copyOf(PURE_TYPED_QUERIES);
  }

  /**
   * Reification-descriptor queries covered by Slice 12, for the
   * check harness. The returned list is a copy; mutating it never
   * affects the gate. See Note [PureTH Slice 12 include DAGs,
   * VA-ANSI rendering, and reify descriptors] in {@code
   * GhcJvm.Frontend.PureThSplice}.
   */
  static List<String> pureReifyQueriesForCheck() {
    return List.copyOf(PURE_REIFY_QUERIES);
  }

  /**
   * Declaration-splice vocabulary covered by Slice 13, for the check
   * harness. The returned list is a copy; mutating it never affects
   * the gate. See Note [PureTH Slice 13 radix literals,
   * short-circuit, and decl splices] in {@code
   * GhcJvm.Frontend.PureThSplice}.
   */
  static List<String> pureDeclSplicesForCheck() {
    return List.copyOf(PURE_DECL_SPLICES);
  }

  /**
   * Pattern-splice vocabulary covered by Slice 14, for the check
   * harness. The returned list is a copy; mutating it never affects
   * the gate. See Note [PureTH Slice 14 stringification, blue paint,
   * and pattern splices] in {@code GhcJvm.Frontend.PureThSplice}.
   */
  static List<String> purePatSplicesForCheck() {
    return List.copyOf(PURE_PAT_SPLICES);
  }

  /**
   * Lift-dictionary vocabulary covered by Slice 14, for the check
   * harness. The returned list is a copy; mutating it never affects
   * the gate. See Note [PureTH Slice 14 stringification, blue paint,
   * and pattern splices] in {@code GhcJvm.Frontend.PureThSplice}.
   */
  static List<String> pureLiftDictsForCheck() {
    return List.copyOf(PURE_LIFT_DICTS);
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
