// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.driver;

import ghcjvm.compiler.driver.PkgCasModuleCache.CacheCorruptException;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Collections;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;
import java.util.TreeMap;

/**
 * Opt-in program-level {@code .pkg-cas} cache for the source-build driver
 * (Track #1, Slice 4).
 *
 * <p>Slice 3 proved per-module content-addressed caching ({@link
 * PkgCasModuleCache}) with a stub backend. This seam wires the same
 * primitive into the live {@link DriverPipeline}: when a cache directory
 * is configured, the driver keys the whole compiled program jar on the
 * exact fresh JSTG document bytes plus the boot snapshot, the JSTG ABI,
 * the opt level, and the effective frontend flags. A clean rebuild is a
 * verified entry hit with zero compiler subprocess invocations and
 * byte-identical outputs; any upstream {@code .hs} edit changes the
 * edited module's digest (hence its module key, its dependents' keys,
 * and the program key) into a deterministic miss; a bit-flipped,
 * truncated, or skew entry fails the build closed with an attributed
 * stage instead of silently poisoning outputs.
 *
 * <p>Default-on since the WO-P1 zero-{@code /tmp} cutover: with no
 * directory configured ({@code ghcjvm.pkgCasDir} unset and {@code
 * GHC_JVM_PKG_CAS_DIR} unset) the driver owns the pipeline through
 * the default cache directory ({@link #defaultCacheDirFor}, an
 * output-adjacent {@code .ghcjvm-pkg-cas} sibling that never touches
 * {@code /tmp}), so a clean rebuild is a verified entry hit with zero
 * compiler subprocess invocations. An explicit directory ({@code
 * --pkg-cas-dir DIR} or {@code GHC_JVM_PKG_CAS_DIR=DIR}) overrides the
 * default deterministically; an explicitly blank spelling on either
 * side ({@code --pkg-cas-dir=} is rejected by the CLI, but {@code
 * GHC_JVM_PKG_CAS_DIR=} or a blank property reaches the driver) is
 * the explicit opt-out, and every method below is unreachable from the
 * driver on that path. {@code -fforce-recomp} (a real GHC flag that
 * rides verbatim to the frontend) bypasses lookup for that build while
 * still repopulating the entry, so the next plain build hits again.
 *
 * <p>Note [PkgCas Driver Cache]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * The driver cache fires in a fixed canonical order, and the first
 * anomaly fails closed before anything publishes:
 *
 * <ol>
 *   <li>Resolution ({@link #resolveCacheDir}, {@link
 *       #isExplicitlyDisabled}, {@link #defaultCacheDirFor}): a
 *       non-blank system property {@code ghcjvm.pkgCasDir} (set by
 *       {@code --pkg-cas-dir}) wins, then a non-blank {@code
 *       GHC_JVM_PKG_CAS_DIR} environment. An explicitly blank spelling
 *       on either side is the identity opt-out (the driver skips the
 *       cache exactly as before). When both sides are unset the
 *       WO-P1 default owns the pipeline through {@link
 *       #defaultCacheDirFor}: the output-adjacent {@code
 *       .ghcjvm-pkg-cas} sibling, never {@code /tmp}.</li>
 *   <li>Planning ({@link #planForDocuments}): every fresh document is
 *       hashed, its {@code module.name} and {@code
 *       interface.imports} (module plus interface hash) are parsed,
 *       and intra-build edges bind to the exact upstream document
 *       digests. A missing module name, a malformed import row, or an
 *       unreadable document fails the build loudly: the driver never
 *       guesses an identity or a dependency.</li>
 *   <li>Key derivation: each module key is {@link
 *       PkgCasModuleCache#cacheKey} over its own digest plus its
 *       direct upstream digests (content hashes, so no topological
 *       order is required and import cycles cannot deadlock the key
 *       closure); the program digest additionally covers every import
 *       edge hash and the boot snapshot, and the program entry binds
 *       the full module-key map. Any byte edit anywhere in the
 *       closure yields another key: misses are deterministic, never
 *       false hits.</li>
 *   <li>Hit path: {@link #lookupProgram} re-verifies magic, version,
 *       embedded key, bounds, trailer digest, and key re-derivation;
 *       any anomaly throws {@link CacheCorruptException} and the
 *       driver fails without publishing. A hit skips the compiler
 *       subprocess entirely; downstream validation, loader-check,
 *       assembly, and publish still run over the restored bytes.</li>
 *   <li>Miss path: the compiler runs exactly as without the cache,
 *       and the fresh program jar is stored atomically with a
 *       read-your-write re-verification. A store anomaly fails the
 *       build instead of publishing past a suspect cache.</li>
 * </ol>
 *
 * <p>Slice 5 multi-module closure ({@code -XCPP}, PureTH, {@code
 * .hs-boot}): the key material binds the caller-supplied frontend
 * flags verbatim ({@code -XCPP}, {@code -D}/{@code -U}, {@code -I},
 * {@code -XTemplateHaskell}, and friends, sorted), so a macro-flag
 * change is a deterministic miss even when the expansion is
 * unaffected. Included {@code .h} contents, PureTH splice
 * expansions, and {@code .hs-boot} companions carry no separate key:
 * the frontend always reruns ahead of lookup, so any semantic change
 * moves a fresh document digest, hence its module key, its
 * dependents' edge hashes, and the program key. Boot companions emit
 * no extra document and {@code {-# SOURCE #-}} edges never surface in
 * {@code interface.imports}; genuine import cycles still plan (direct
 * digests bind with no topological order required) and invalidate
 * transitively through the program digest, which binds every module
 * digest.
 *
 * <p>The class is immutable and thread-safe: all state lives in the
 * caller's maps and the filesystem, and concurrent lookups share
 * nothing. The entry format is documented in {@code PkgCasModuleCache}.
 *
 * <p>Plan throughput: every fresh document is read and parsed exactly
 * once per plan (digest plus header fields from the same bytes), never
 * re-read per header probe. See Note [Driver boot publish throughput]
 * in {@code Resources}: digests and refusals are unchanged, only the
 * redundant file and parse passes are gone.
 */
public final class PkgCasDriverCache {
  /**
   * Environment opt-in: the program-cache directory. Blank or unset
   * disables the cache; the system property {@link #PROP_DIR} wins
   * when both are set.
   */
  public static final String ENV_DIR = "GHC_JVM_PKG_CAS_DIR";

  /**
   * System-property opt-in: the program-cache directory. Set by the
   * {@code --pkg-cas-dir} driver flag; wins over {@link #ENV_DIR}.
   * The read site in {@link #resolveCacheDir} spells the same literal
   * (pinned by the check) so the flag-sprawl audit sees the reader.
   */
  public static final String PROP_DIR = "ghcjvm.pkgCasDir";

  /** Driver CLI flag enabling the program cache ({@code --pkg-cas-dir DIR}). */
  public static final String CLI_FLAG = "--pkg-cas-dir";

  /**
   * GHC force-rebuild flag: observed in the request's frontend flags,
   * never stored in key material. A build carrying it skips lookup and
   * repopulates the entry.
   */
  public static final String FORCE_RECOMP = "-fforce-recomp";

  /** Module name the program entry is keyed under. */
  public static final String PROGRAM_MODULE = "program";

  /** Domain tag heading every canonical program-digest document. */
  public static final String PROGRAM_DOMAIN = "pkg-cas-driver-program/v1";

  private PkgCasDriverCache() {}

  /**
   * One program-cache entry: the entry key plus the exact canonical
   * key-material document the key is the SHA-256 of. The material is
   * embedded in the stored entry for re-derivation on lookup.
   */
  public record ProgramEntry(String keyHex, byte[] material) {
    /** Rejects nulls, malformed keys, and empty material. */
    public ProgramEntry {
      Objects.requireNonNull(keyHex, "keyHex");
      Objects.requireNonNull(material, "material");
      if (!isDigest(keyHex)) {
        throw new IllegalArgumentException(
            "keyHex must be lowercase 64-hex SHA-256, got: " + keyHex);
      }
      if (material.length == 0) {
        throw new IllegalArgumentException("material must not be empty");
      }
      material = material.clone();
    }
  }

  /**
   * The planned cache inputs for one driver compile: the per-module
   * specs (name-sorted), the fresh document digests, the derived
   * module keys, and the program entry binding them all.
   */
  public record ProgramPlan(
      List<PkgCasModuleCache.ModuleSpec> specs,
      Map<String, String> moduleDigests,
      Map<String, String> moduleKeys,
      ProgramEntry program) {
    /** Copies every collection; rejects nulls. */
    public ProgramPlan {
      Objects.requireNonNull(specs, "specs");
      Objects.requireNonNull(moduleDigests, "moduleDigests");
      Objects.requireNonNull(moduleKeys, "moduleKeys");
      Objects.requireNonNull(program, "program");
      specs = List.copyOf(specs);
      moduleDigests = Map.copyOf(moduleDigests);
      moduleKeys = Map.copyOf(moduleKeys);
    }
  }

  /**
   * Resolves the program-cache directory: the system property {@code
   * ghcjvm.pkgCasDir} (set by {@code --pkg-cas-dir}, spelled {@link
   * #PROP_DIR} there) wins, then the {@link #ENV_DIR} environment.
   * The property is read by literal (not via {@link #PROP_DIR}) so the
   * flag-sprawl audit observes a real production reader. Blank on both
   * sides is the identity opt-out ({@link Optional#empty}).
   */
  public static Optional<Path> resolveCacheDir() {
    return resolveCacheDir(System.getProperty("ghcjvm.pkgCasDir"), System.getenv(ENV_DIR));
  }

  /**
   * Pure resolution seam for tests: the first non-blank spelling wins;
   * nulls and blanks are the opt-out.
   */
  static Optional<Path> resolveCacheDir(String propValue, String envValue) {
    String raw = propValue != null && !propValue.isBlank() ? propValue : envValue;
    if (raw == null || raw.isBlank()) {
      return Optional.empty();
    }
    return Optional.of(Path.of(raw.strip()));
  }

  /**
   * The WO-P1 default cache directory for one build: the {@code
   * .ghcjvm-pkg-cas} sibling of the requested output (same parent
   * directory, hence the same filesystem, so entry publication stays
   * an atomic rename). Output-adjacent by construction, so the default
   * path never stages through {@code /tmp} and never consults {@code
   * TMPDIR}: a read-only or unwritable {@code TMPDIR} leaves default
   * builds untouched. Deterministic in the output path, so a repeat
   * build reuses the same directory and hits. The caller creates the
   * directory (via the entry store) and fails closed when it is
   * unwritable; this method itself touches nothing.
   */
  public static Path defaultCacheDirFor(Path output) {
    Objects.requireNonNull(output, "output");
    Path parent = output.toAbsolutePath().getParent();
    if (parent == null) {
      parent = Path.of(".").toAbsolutePath();
    }
    return parent.resolve(".ghcjvm-pkg-cas");
  }

  /**
   * True when the cache is explicitly disabled: either spelling is set
   * but blank, while neither spells a directory. A non-blank spelling
   * on either side names a directory (see {@link #resolveCacheDir})
   * and is never an opt-out; both sides unset selects the WO-P1
   * default ({@link #defaultCacheDirFor}), never this opt-out.
   */
  public static boolean isExplicitlyDisabled() {
    return isExplicitlyDisabled(
        System.getProperty("ghcjvm.pkgCasDir"), System.getenv(ENV_DIR));
  }

  /**
   * Pure disablement seam for tests: blank-but-set on either side with
   * no directory spelled anywhere is the explicit opt-out.
   */
  static boolean isExplicitlyDisabled(String propValue, String envValue) {
    if (propValue != null && !propValue.isBlank()) {
      return false;
    }
    if (envValue != null && !envValue.isBlank()) {
      return false;
    }
    return propValue != null || envValue != null;
  }

  /** True when the request carries {@code -fforce-recomp}: skip lookup, repopulate. */
  public static boolean isForceRecomp(List<String> extraFrontendArgs) {
    Objects.requireNonNull(extraFrontendArgs, "extraFrontendArgs");
    return extraFrontendArgs.contains(FORCE_RECOMP);
  }

  /**
   * The key-material flags for one request: the frontend flags minus
   * {@code -fforce-recomp}, which is a driver directive rather than a
   * codegen input, so a forced rebuild stores under the key the next
   * plain build looks up.
   */
  public static List<String> cacheExtraArgs(List<String> extraFrontendArgs) {
    Objects.requireNonNull(extraFrontendArgs, "extraFrontendArgs");
    List<String> kept = new ArrayList<>();
    for (String arg : extraFrontendArgs) {
      Objects.requireNonNull(arg, "extraFrontendArgs element");
      if (!FORCE_RECOMP.equals(arg)) {
        kept.add(arg);
      }
    }
    return List.copyOf(kept);
  }

  /**
   * Plans the program-cache inputs for one driver compile over the
   * fresh JSTG documents: hashes every document, parses module names
   * and import edges, derives one module key per document, and binds
   * them (plus the boot snapshot) into the program entry. The {@code
   * bootHashes} are the discovery snapshot SHA-256s ({@code
   * Resources.bootDocs}, already re-verified at discovery). An empty
   * document list, an unreadable document, a missing module name, or
   * a malformed import row fails loudly: the driver never plans a
   * cache entry it could not attribute.
   */
  public static ProgramPlan planForDocuments(
      List<Path> docs,
      String jstgAbi,
      String opt,
      List<String> extraArgs,
      List<String> bootHashes) throws IOException {
    Objects.requireNonNull(docs, "docs");
    Objects.requireNonNull(jstgAbi, "jstgAbi");
    Objects.requireNonNull(opt, "opt");
    Objects.requireNonNull(extraArgs, "extraArgs");
    Objects.requireNonNull(bootHashes, "bootHashes");
    if (docs.isEmpty()) {
      throw new IllegalArgumentException("docs must not be empty");
    }
    Map<String, String> digests = new LinkedHashMap<>();
    Map<String, Map<String, String>> importsByModule = new LinkedHashMap<>();
    for (Path doc : docs) {
      Objects.requireNonNull(doc, "docs element");
      // One read plus one parse per document: the digest and both
      // header probes share the same bytes (see the class note).
      // Refusals keep their exact messages and order.
      DocView view = readDocView(doc);
      if (digests.putIfAbsent(view.name(), view.digest()) != null) {
        throw new IOException(
            "pkg-cas driver cache: duplicate module " + view.name() + " in fresh documents");
      }
      importsByModule.put(view.name(), view.imports());
    }
    List<PkgCasModuleCache.ModuleSpec> specs = new ArrayList<>();
    List<String> names = new ArrayList<>(digests.keySet());
    Collections.sort(names);
    for (String name : names) {
      List<String> deps = new ArrayList<>();
      for (String dep : importsByModule.get(name).keySet()) {
        if (digests.containsKey(dep) && !dep.equals(name)) {
          deps.add(dep);
        }
      }
      Collections.sort(deps);
      specs.add(new PkgCasModuleCache.ModuleSpec(name, digests.get(name), deps));
      if (importsByModule.get(name).containsKey(name)) {
        throw new IOException(
            "pkg-cas driver cache: module imports itself: " + name);
      }
    }
    Map<String, String> moduleKeys = moduleKeys(specs, digests, jstgAbi, opt, extraArgs);
    Map<String, String> edges = new LinkedHashMap<>();
    for (Map.Entry<String, Map<String, String>> entry : importsByModule.entrySet()) {
      for (Map.Entry<String, String> edge : entry.getValue().entrySet()) {
        edges.put(entry.getKey() + "->" + edge.getKey(), edge.getValue());
      }
    }
    String programDigest = programDigestHex(digests, edges, bootHashes);
    List<String> sortedArgs = new ArrayList<>(extraArgs);
    Collections.sort(sortedArgs);
    Map<String, String> sortedKeys = new TreeMap<>(moduleKeys);
    byte[] material = PkgCasModuleCache.renderMaterial(
        PROGRAM_MODULE, programDigest, jstgAbi, opt, sortedArgs, sortedKeys);
    String key = PkgCasModuleCache.sha256Hex(material);
    String check = PkgCasModuleCache.cacheKey(
        PROGRAM_MODULE, programDigest, jstgAbi, opt, extraArgs, moduleKeys);
    if (!check.equals(key)) {
      throw new IllegalStateException(
          "pkg-cas driver cache: program key render drift (internal error)");
    }
    return new ProgramPlan(
        List.copyOf(specs), Map.copyOf(digests), Map.copyOf(moduleKeys),
        new ProgramEntry(key, material));
  }

  /**
   * Derives one module key per spec over the module's own document
   * digest plus its direct intra-build upstream digests (content
   * hashes, so no topological order is required and import cycles
   * cannot deadlock the closure; the program digest still binds every
   * edge). Mirrors {@link PkgCasModuleCache#cacheKey} field for field.
   */
  public static Map<String, String> moduleKeys(
      List<PkgCasModuleCache.ModuleSpec> specs,
      Map<String, String> moduleDigests,
      String jstgAbi,
      String opt,
      List<String> extraArgs) {
    Objects.requireNonNull(specs, "specs");
    Objects.requireNonNull(moduleDigests, "moduleDigests");
    Objects.requireNonNull(jstgAbi, "jstgAbi");
    Objects.requireNonNull(opt, "opt");
    Objects.requireNonNull(extraArgs, "extraArgs");
    // One validation plus one sort for the whole plan: the first
    // module builds the shared copy and every later module reuses it
    // (see the class note). Lazily built so the per-spec refusals
    // above keep their exact legacy order.
    List<String> sortedArgs = null;
    Map<String, String> keys = new LinkedHashMap<>();
    for (PkgCasModuleCache.ModuleSpec spec : specs) {
      Objects.requireNonNull(spec, "specs element");
      String digest = moduleDigests.get(spec.name());
      if (digest == null) {
        throw new IllegalArgumentException(
            "pkg-cas driver cache: no digest for module " + spec.name());
      }
      if (!digest.equals(spec.normalizedDigestHex())) {
        throw new IllegalArgumentException(
            "pkg-cas driver cache: digest skew for module " + spec.name());
      }
      Map<String, String> bound = new LinkedHashMap<>();
      for (String dep : spec.deps()) {
        String depDigest = moduleDigests.get(dep);
        if (depDigest == null) {
          throw new IllegalArgumentException(
              "pkg-cas driver cache: no digest for dependency "
                  + dep + " of " + spec.name());
        }
        bound.put(dep, depDigest);
      }
      if (sortedArgs == null) {
        sortedArgs = PkgCasModuleCache.sortedValidatedArgs(extraArgs);
      }
      keys.put(spec.name(),
          PkgCasModuleCache.cacheKeySortedArgs(
              spec.name(), digest, jstgAbi, opt, sortedArgs, bound));
    }
    return Map.copyOf(keys);
  }

  /**
   * Renders the canonical program-digest document (the exact bytes
   * hashed into the program entry's {@code mstg} field) and returns
   * its lowercase hex SHA-256: the domain tag, every {@code
   * module name=digest} line in name order, every {@code edge
   * importer->imported=interface-hash} line in sorted order, and every
   * {@code boot hash} line in sorted order, each {@code \n}-terminated.
   */
  public static String programDigestHex(
      Map<String, String> moduleDigests,
      Map<String, String> importHashes,
      List<String> bootHashes) {
    Objects.requireNonNull(moduleDigests, "moduleDigests");
    Objects.requireNonNull(importHashes, "importHashes");
    Objects.requireNonNull(bootHashes, "bootHashes");
    StringBuilder out = new StringBuilder();
    out.append(PROGRAM_DOMAIN).append('\n');
    appendModules(out, moduleDigests);
    appendEdges(out, importHashes);
    appendBoots(out, bootHashes);
    return PkgCasModuleCache.sha256Hex(
        out.toString().getBytes(StandardCharsets.UTF_8));
  }

  private static void appendModules(
      StringBuilder out, Map<String, String> moduleDigests) {
    for (String name : new TreeMap<>(moduleDigests).keySet()) {
      String digest = moduleDigests.get(name);
      Objects.requireNonNull(digest, "moduleDigests value");
      requireDigest("moduleDigests value", digest);
      out.append("module ").append(name).append('=').append(digest).append('\n');
    }
  }

  private static void appendEdges(
      StringBuilder out, Map<String, String> importHashes) {
    for (Map.Entry<String, String> edge : new TreeMap<>(importHashes).entrySet()) {
      requireToken("importHashes value", edge.getValue());
      out.append("edge ").append(edge.getKey()).append('=').append(edge.getValue())
          .append('\n');
    }
  }

  private static void appendBoots(StringBuilder out, List<String> bootHashes) {
    List<String> boots = new ArrayList<>(bootHashes);
    Collections.sort(boots);
    for (String boot : boots) {
      Objects.requireNonNull(boot, "bootHashes element");
      requireDigest("bootHashes element", boot);
      out.append("boot ").append(boot).append('\n');
    }
  }

  /**
   * The module name of one fresh JSTG document: the {@code module.name}
   * string field. A missing, non-string, blank, or line-structured
   * name fails loudly: the driver never guesses a cache identity.
   */
  public static String moduleNameOf(Path doc) throws IOException {
    Objects.requireNonNull(doc, "doc");
    return moduleNameOf(parseDoc(doc), doc);
  }

  /**
   * One fresh document read exactly once: its content digest plus the
   * parsed header fields, sharing the same bytes. The plan path uses
   * this so an N-module build performs N reads and N parses, not 3N
   * reads and 2N parses; digests, names, edges, and every refusal are
   * unchanged.
   */
  private record DocView(String name, String digest, Map<String, String> imports) {}

  /** Reads, digests, and parses one fresh document in a single pass. */
  private static DocView readDocView(Path doc) throws IOException {
    byte[] bytes = readDoc(doc);
    Map<String, Object> root = parseBytes(doc, bytes);
    return new DocView(
        moduleNameOf(root, doc), PkgCasModuleCache.sha256Hex(bytes), importsOf(root, doc));
  }

  /** The module-name probe over already-parsed header bytes. */
  private static String moduleNameOf(Map<String, Object> root, Path doc) throws IOException {
    Object module = root.get("module");
    String name;
    if (module instanceof Map<?, ?> fields) {
      Object raw = fields.get("name");
      if (!(raw instanceof String text)) {
        throw new IOException(
            "pkg-cas driver cache: document has no module.name string: " + doc);
      }
      name = text;
    } else if (module instanceof String text) {
      name = text;
    } else {
      throw new IOException(
          "pkg-cas driver cache: document has no module object: " + doc);
    }
    if (name.isEmpty() || name.indexOf('\n') >= 0 || name.indexOf('=') >= 0) {
      throw new IOException(
          "pkg-cas driver cache: malformed module name in " + doc);
    }
    return name;
  }

  /**
   * The import edges of one fresh JSTG document: the {@code
   * interface.imports} rows as {@code imported module -> interface
   * hash}, where the hash is the frontend's opaque token (32-hex on
   * the pinned frontend, never redefined here). A missing {@code
   * interface} or {@code imports} section is the empty edge set; a
   * malformed row (missing module, empty or line-structured hash,
   * line-structured name) fails loudly so the program digest can
   * never silently drop a dependency.
   */
  public static Map<String, String> importsOf(Path doc) throws IOException {
    Objects.requireNonNull(doc, "doc");
    return importsOf(parseDoc(doc), doc);
  }

  /** The import-edges probe over already-parsed header bytes. */
  private static Map<String, String> importsOf(Map<String, Object> root, Path doc)
      throws IOException {
    Object iface = root.get("interface");
    if (iface == null) {
      return Map.of();
    }
    if (!(iface instanceof Map<?, ?> fields)) {
      throw new IOException(
          "pkg-cas driver cache: interface is not an object in " + doc);
    }
    Object rows = fields.get("imports");
    if (rows == null) {
      return Map.of();
    }
    if (!(rows instanceof List<?> list)) {
      throw new IOException(
          "pkg-cas driver cache: interface.imports is not an array in " + doc);
    }
    Map<String, String> edges = new LinkedHashMap<>();
    for (Object row : list) {
      putEdge(edges, row, doc);
    }
    return Map.copyOf(edges);
  }

  // The interface hash is the frontend's opaque 32-hex token, not
  // a SHA-256: it rides as an opaque line-structured token so the
  // program digest binds it without redefining it.
  private static void putEdge(Map<String, String> edges, Object row, Path doc)
      throws IOException {
    if (!(row instanceof Map<?, ?> columns)) {
      throw new IOException(
          "pkg-cas driver cache: interface.imports row is not an object in " + doc);
    }
    Object module = columns.get("module");
    Object hash = columns.get("hash");
    if (!(module instanceof String name) || !(hash instanceof String hex)) {
      throw new IOException(
          "pkg-cas driver cache: interface.imports row lacks module/hash in " + doc);
    }
    if (name.isEmpty() || name.indexOf('\n') >= 0 || name.indexOf('=') >= 0) {
      throw new IOException(
          "pkg-cas driver cache: malformed import name in " + doc);
    }
    requireToken("interface.imports hash", hex);
    if (edges.putIfAbsent(name, hex) != null) {
      throw new IOException(
          "pkg-cas driver cache: duplicate import " + name + " in " + doc);
    }
  }

  /**
   * Looks up one program entry: a hit with verified bytes, a clean
   * miss when the file is absent, or {@link CacheCorruptException}
   * fail-closed on any integrity anomaly. Never returns partial or
   * substituted bytes.
   */
  public static Optional<byte[]> lookupProgram(Path cacheDir, String keyHex)
      throws IOException, CacheCorruptException {
    Objects.requireNonNull(cacheDir, "cacheDir");
    Objects.requireNonNull(keyHex, "keyHex");
    return PkgCasModuleCache.lookup(cacheDir, keyHex);
  }

  /**
   * Stores one program jar under its entry atomically with a
   * read-your-write re-verification. An empty jar or a material that
   * re-derives another key fails loudly and writes nothing.
   */
  public static void storeProgram(Path cacheDir, ProgramEntry entry, byte[] programBytes)
      throws IOException, CacheCorruptException {
    Objects.requireNonNull(cacheDir, "cacheDir");
    Objects.requireNonNull(entry, "entry");
    Objects.requireNonNull(programBytes, "programBytes");
    PkgCasModuleCache.store(cacheDir, entry.keyHex(), entry.material(), programBytes);
  }

  /** Reads one document's bytes; an unreadable document fails loudly. */
  private static byte[] readDoc(Path doc) throws IOException {
    try {
      return Files.readAllBytes(doc);
    } catch (IOException e) {
      throw new IOException(
          "pkg-cas driver cache: cannot read document " + doc + ": " + e.getMessage(), e);
    }
  }

  /**
   * Parses one document as a JSON object; malformed bytes fail loudly.
   * Compiler documents parse under the document depth bound. See Note
   * [JSTG document depth] in {@code driver.Json}: the install-record
   * bound (64) refuses real frontend output (75 deep for {@code
   * simplCore/should_compile:T18013}'s helper at every opt level, 302
   * deep at the boot-closure peak), which the cache only reads for its
   * shallow header fields.
   */
  private static Map<String, Object> parseDoc(Path doc) throws IOException {
    return parseBytes(doc, readDoc(doc));
  }

  /** Parses already-read document bytes; malformed bytes fail loudly. */
  private static Map<String, Object> parseBytes(Path doc, byte[] bytes) throws IOException {
    Object root;
    try {
      root = Json.parse(
          new String(bytes, StandardCharsets.UTF_8), Json.MAX_DOCUMENT_DEPTH);
    } catch (IOException e) {
      throw new IOException(
          "pkg-cas driver cache: document is not JSON " + doc + ": " + e.getMessage(), e);
    }
    return Json.obj(root, "JSTG document " + doc);
  }

  private static void requireDigest(String field, String value) {
    if (!isDigest(value)) {
      throw new IllegalArgumentException(
          field + " must be lowercase 64-hex SHA-256");
    }
  }

  /**
   * Rejects empty or line-structured tokens: the program digest is
   * line-structured, so a newline or {@code =} inside a value would
   * alias two different closures onto one document.
   */
  private static void requireToken(String field, String value) {
    if (value.isEmpty() || value.indexOf('\n') >= 0 || value.indexOf('=') >= 0) {
      throw new IllegalArgumentException(
          field + " must be a non-empty =/newline-free token");
    }
  }

  /** Lowercase 64-hex SHA-256 shape (mirrors the Slice 3 gate). */
  static boolean isDigest(String value) {
    if (value == null || value.length() != 64) {
      return false;
    }
    for (int i = 0; i < 64; i++) {
      char c = value.charAt(i);
      boolean hex = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f');
      if (!hex) {
        return false;
      }
    }
    return true;
  }
}
