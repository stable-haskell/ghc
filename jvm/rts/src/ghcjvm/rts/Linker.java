// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.CallSite;
import java.nio.charset.StandardCharsets;
import java.util.HexFormat;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Deque;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Links a program from its classes and link manifests (ADR 0012 section 8).
 *
 * <p>From the entry binding it computes the reachable bindings. A reachable
 * refused binding, a missing identity, an import whose arity or argument
 * representations disagree, a cross-module cycle among reachable top-level
 * constructors stops the link before any block runs. A constructor cycle
 * inside one module links through final-after-link holders (XS-OD-2).
 * Module import cycles ({@code hs-boot}) link per strongly connected
 * component (ADR 0016): each SCC is planned as one unit, every member is
 * constructed, then the intra-SCC import slots are filled. Unreachable
 * imports and statics stay null.
 *
 * <p>Linking has two phases. {@link #plan} makes every check for every module
 * the entry needs, including the class checks and every static-defect check
 * (flavor, representation, cycle, reachability): it builds only values that
 * need no instance (nullary constructors, addresses). Only then does
 * {@link #instance} define and construct classes. A generated class's
 * constructor therefore never runs for a program that is refused. After all
 * instances exist, {@link #fillCafs} fills every deferred slot in one pass:
 * cross-module CAF slots, own-CAF slots (asserted identical to the
 * constructor-written resident: one logical writer), static constructors
 * (function fields become {@code Pap.ofFunction} values, CAF fields the
 * registry cells), and lifted {@code closure} slots (functions become PAPs;
 * CAFs reuse their registry cells). A reachable cross-module CAF reference,
 * and any static constructor or closure field naming another module's
 * binding, pulls the owner's
 * module into the planned and constructed set like an import.
 *
 * <p>Both {@code plan} and {@code instance} walk the module-import graph with
 * an explicit work list (RC-10): a chain of imports can be longer than the
 * Java stack allows. Manifest field representations and static word literals
 * become {@link Refused}, never unchecked parse exceptions (RC-9). Module
 * classes must live under {@code hs/<unit>/<module>} (RC-16).
 */
public final class Linker {
  /** A link refusal. */
  public static final class Refused extends Exception {
    @java.io.Serial private static final long serialVersionUID = 1L;

    public Refused(String message) {
      super(message);
    }
  }

  private record Binding(String module, Map<String, Object> entry) {}

  /**
   * Wave 22B: the link-published symbol for a module's {@code Code} singleton
   * instance (see {@link #defineModule}). Must equal {@code
   * ghcjvm.compiler.Codegen#codeSingletonSymbol}: the internal class name is
   * unique per module, and the {@code #$code} suffix cannot collide with the
   * JSON-rendered constructor keys in the same table.
   */
  private static String codeSingletonSymbol(String className) {
    return className + "#$code";
  }

  /** A checked module: its class, namespace prefix, imports, statics and constructors. */
  private record Plan(String className, String modulePrefix, String[] importModules, int[] importLabels, Object[] statics,
      Info[] constructors, List<CafFill> cafFills, List<OwnCaf> ownCafs, List<ClosureFunctionFill> closureFunctions,
      List<ClosureCafFill> closureCafs, List<String> staticOwners) {}

  /**
   * A reachable cross-module CAF slot. The cell cannot be built during {@link #plan}: it needs the owning module's
   * instance. {@link #link} fills it from the owner's registered cell in one pass after all instances exist.
   */
  private record CafFill(int index, String module, String key, int label) {}

  /**
   * A reachable own-CAF slot. The module's constructor already wrote the
   * registry resident; the fill pass writes the same resident again and
   * asserts identity, so the two writes are one logical writer (XR-7).
   */
  private record OwnCaf(int index, String key, int label) {}

  /** A reachable lifted binding value whose function PAP needs its owner's constructed instance. */
  private record ClosureFunctionFill(int index, String owner, String key, int label) {}

  /** A reachable lifted CAF binding value; an owner module's slot still asserts its constructor-written resident. */
  private record ClosureCafFill(int index, String owner, String key, int label) {}

  /** A statics-array slot naming a deferred static constructor. */
  private record Slot(String module, int index) {}

  /** A validated static-constructor argument: a word, or a reference of a resolved flavor. */
  private static final class StaticArg {
    static final int WORD = 0;
    static final int NULLARY = 1;
    static final int ADDR = 2;
    static final int FUNC = 3;
    static final int CAF = 4;
    static final int STATIC = 5;
    static final int LABEL = 6;
    static final int NULL_ADDR = 7;

    final int flavor;
    final long word;
    final String key;
    final String owner;
    final int label;
    /** Label-literal discriminator ({@code function}/{@code data}), LABEL only; null when unrecorded. */
    final String what;

    private StaticArg(int flavor, long word, String key, String owner, int label, String what) {
      this.flavor = flavor;
      this.word = word;
      this.key = key;
      this.owner = owner;
      this.label = label;
      this.what = what;
    }

    static StaticArg word(long word) {
      return new StaticArg(WORD, word, null, null, -1, null);
    }

    static StaticArg target(int flavor, String key, String owner, int label) {
      return new StaticArg(flavor, 0, key, owner, label, null);
    }

    static StaticArg label(String name, String what) {
      return new StaticArg(LABEL, 0, name, null, -1, what);
    }
  }

  /** A validated static constructor: its descriptor and its arguments in field order. */
  private record StaticPlan(Info info, List<StaticArg> args, String conKey) {}

  /** Iterative Tarjan frame: a static under validation and its next static successor to visit. */
  private static final class TarjanFrame {
    final String key;
    final List<String> successors;
    int next;

    TarjanFrame(String key, List<String> successors) {
      this.key = key;
      this.successors = successors;
    }
  }

  /**
   * Iterative Tarjan frame for {@link #plan}: DFS state plus the checked
   * module data, published as a {@link Plan} only when its SCC completes.
   * Successors visit CAF edges before import edges, the order the pre-SCC
   * two-push-loop walk produced, so refusal precedence is unchanged.
   */
  private static final class ModuleFrame {
    final String module;
    List<String> successors = List.of();
    int next;
    String[] importModules;
    int[] importLabels;
    Object[] statics;
    Info[] constructors;
    List<CafFill> cafFills;
    List<OwnCaf> ownCafs;
    List<String> staticOwners;
    String className;
    String modulePrefix;

    ModuleFrame(String module) {
      this.module = module;
    }
  }

  private final Map<String, Map<String, Object>> manifests = new HashMap<>();
  /**
   * Wave 35D lazy manifest index (lazy jar path only): candidate manifest
   * entry paths per module, inverted from {@code
   * hs/&lt;unit&gt;/&lt;Mod/Path&gt;.link.json} entry names with zero entry
   * inflation at construction. Normally one path per module; a module with
   * no candidates is absent, and extra candidates for one module are
   * fetched together so the shared ingest keeps the duplicate-manifest
   * refusal. Entry names that do not invert to a module are parsed eagerly
   * at construction (legacy parity; real program jars have none).
   */
  private final Map<String, List<String>> manifestCandidates = new HashMap<>();
  /** Lazy-path manifest entry paths already fetched. */
  private final Set<String> fetchedManifests = new HashSet<>();
  /** Whether the FFI full-manifest fallback already ran (lazy path only). */
  private boolean allManifestsParsed = false;
  private final Map<String, Binding> bindings = new HashMap<>();
  /**
   * OPT-14 binding indexes built once at construction so {@link #findEntry},
   * {@link #findRoot}, and {@link #reachExtraExceptionRoots} do not rescan
   * all bindings per lookup. Index misses fall back to the legacy linear
   * scan, so behavior is identical even for unindexable shapes. Structured
   * keys (never NUL-delimited strings) so embedded {@code \u0000} can never
   * collide.
   */
  record EntryKey(String module, String name) {}

  record RootKey(
      String declaringModule, String entity, String unit, String module, String name, String ns) {}

  private final Map<EntryKey, Binding> entryIndex = new HashMap<>();
  private final Set<EntryKey> ambiguousEntries = new HashSet<>();
  private final Map<RootKey, Binding> rootIndex = new HashMap<>();
  private final List<Binding> fstableExports = new ArrayList<>();
  /** OPT-14: memoized {@link #prettyKey} renders (parse once per distinct key). */
  private final Map<String, String> prettyCache = new HashMap<>();
  private final Map<String, Info> constructors = new HashMap<>();
  private final Map<String, List<Object>> constructorReps = new HashMap<>();
  /**
   * Wave 35C: non-final so the lazy path can materialize the single shared
   * {@link Loader} after planning fetched exactly the reachable modules'
   * bytes. The eager path assigns it in the constructor exactly as before;
   * every {@link #defineModule} goes through {@link #requireLoader}.
   */
  private Loader loader;
  /**
   * Wave 35C lazy jar view (null on the eager path): central-directory scan
   * plus on-demand entry inflation with the exact {@code
   * Main.readJarInternal} checks. Fetch failures surface as {@link
   * Loader.Rejected} (the load-failed family, exit 5), matching the eager
   * reader's {@code IOException} mapping.
   */
  private final Main.LazyJar lazyJar;
  /** Wave 35C: class bytes fetched on demand, keyed by internal name. */
  private final Map<String, byte[]> lazyClassBytes = new HashMap<>();
  /** Wave 35C: exact class bytes by internal name (emit + boot compare). */
  private final Map<String, byte[]> classBytesByInternal = new HashMap<>();
  /** Wave 35C: exact manifest bytes by module (wired digest + emit). */
  private final Map<String, byte[]> linkJsonByModule = new HashMap<>();
  /**
   * Wave 35C pre-linked boot wiring (null when the jar carries no {@code
   * META-INF/ghcjvm/wired-image.bin}): per-module digests verified before
   * {@link Loader#check}, integer import-wiring cross-checks, and the
   * pre-verified boot-class fast path in {@link #defineModule}.
   */
  private final WiredImage.Image wired;
  private final Set<String> reachable = new HashSet<>();
  private final Map<String, Plan> plans = new HashMap<>();
  private final Map<String, Integer> sccOf = new HashMap<>();
  private final List<List<String>> sccOrder = new ArrayList<>();
  private final Map<String, Info[]> importTables = new HashMap<>();
  private final Map<String, Code> instances = new HashMap<>();
  private final Map<String, Object> staticValues = new HashMap<>();

  /**
   * W15-4 lazy cold-shard mode (TODO line 38, item 1).
   *
   * <p>A compiled module is one class file (Codegen emits a single class per
   * module with private {@code runRange$k} method shards inside it), so the
   * definable shard unit at link time is the module class, not a
   * {@code runRange$k} method: per-method {@code defineClass} is
   * inexpressible without Codegen emission changes (out of scope). A
   * "cold shard" here is therefore a planned-but-unexecuted module class.
   *
   * <p>When {@code -Dghcjvm.lazyShards=true}, {@link #plan} still runs the
   * full check suite <em>including the upfront {@link Loader#verify}</em>
   * for every planned module (ADR 0012 section 1 unchanged: corrupt shard
   * bytes are refused with {@link Loader.Rejected} before ANY class is
   * defined, in both modes), but definition ({@code defineClass} via
   * {@link Loader#load}) plus reflective construction is deferred for
   * modules outside the entry closure (secondary roots and their exclusive
   * dependencies: packaged flush/exception/fstable auxiliaries never
   * referenced by the entry). The deferred set is exactly
   * {@code planned - closure(entry seeds)} over the same successor edges
   * {@link #plan} uses (imports, CAF fills, closure fills, static owners),
   * so no materialized module can name a deferred one (any such edge would
   * pull it into the closure); {@link #ownerInfo} still refuses loudly if
   * that invariant is ever violated. {@link #materializeAuxiliary}
   * defines and fills the deferred shards on demand; production launchers
   * keep the default ({@code false}) and observe byte-identical behavior.
   */
  public static boolean isLazyShards() {
    return Boolean.getBoolean("ghcjvm.lazyShards");
  }

  /**
   * Eager module set for the in-progress {@link #link} family call, or null
   * when lazy mode is off (every planned module is eager, exactly as
   * before). Refreshed by every {@code link} entry point after planning.
   */
  private Set<String> lazyEager = null;

  /** Modules {@link Loader#verify} accepted during {@link #plan}, in plan order. */
  private final Set<String> verifiedShards = new LinkedHashSet<>();

  /** Modules {@link Loader#load} defined during instantiation, in define order. */
  private final Set<String> definedShards = new LinkedHashSet<>();

  /**
   * Auxiliary extra roots (exception CAFs, fstable exports) whose owner
   * module is still deferred in lazy mode; registered by
   * {@link #materializeAuxiliary}. Empty unless lazy mode deferred some.
   */
  private final List<Binding> pendingAuxExtras = new ArrayList<>();

  /**
   * Latched auxiliary-materialization failure (W15-FIX2 P1). The first
   * {@link #materializeAuxiliary} or {@link #materializeDeferredForeignExports}
   * failure (validation or commit) is retained so a retry rethrows instead
   * of silently returning {@code 0} as if the batch had succeeded. Set only
   * inside the auxiliary wave; read on entry to both materialize paths.
   */
  private Throwable auxMaterializeFailure = null;

  /** Snapshot of modules verified upfront (both modes verify every planned module). */
  public Set<String> verifiedShards() {
    return new LinkedHashSet<>(verifiedShards);
  }

  /** Snapshot of modules defined so far, in define order. */
  public Set<String> definedShards() {
    return new LinkedHashSet<>(definedShards);
  }

  /** Snapshot of planned-but-not-yet-defined (cold, deferred) modules. */
  public Set<String> deferredShards() {
    Set<String> deferred = new LinkedHashSet<>(plans.keySet());
    deferred.removeAll(instances.keySet());
    return deferred;
  }

  /** Number of planned module shards (the link universe for this program). */
  public int plannedShardCount() {
    return plans.size();
  }

  /** Number of modules verified upfront. */
  public int verifiedShardCount() {
    return verifiedShards.size();
  }

  /** Number of module classes defined so far. */
  public int definedShardCount() {
    return definedShards.size();
  }

  /**
   * GC-trace accessor (Goal 0024 weak family). Snapshot of the fully
   * built static values (constructors, addresses, function PAPs) for
   * the snapshot's statics roots. Linker-owned nullary constructor
   * constants (the canonical constructor-slot carriers) are included
   * as semantic roots alongside the built values
   * (NULLARY-STATIC-REUSE): every guestStatic carrier the copy seam
   * may elide must stay traceable, and no cache implies liveness.
   * Values are non-null by construction (unbuilt statics refuse at
   * link); CAF cells live in {@link CafRegistry} and generated infos
   * arrays stay administrative. Valid only after {@link #link}
   * completes; neither table is mutated afterwards.
   */
  public List<Object> staticsSnapshot() {
    List<Object> out = new ArrayList<>(staticValues.values());
    out.addAll(nullary.values());
    return out;
  }
  private final Map<String, Con> nullary = new HashMap<>();
  /** Validated static constructors by key. */
  private final Map<String, StaticPlan> staticPlans = new HashMap<>();
  /** Every deferred slot naming each static constructor. */
  private final Map<String, List<Slot>> staticSlots = new HashMap<>();
  /**
   * Validated static keys in dependency-first build order, grouped by strongly connected component. Singletons build
   * directly; a multi-member (or self-loop) group is an admitted intra-module cycle (XS-OD-2) whose members build in
   * sorted order with holders in not-yet-built fields.
   */
  private final List<List<String>> buildOrder = new ArrayList<>();
  /**
   * Tarjan validation state shared across {@link #validateStatics} calls (XC-1). {@link #plan} validates one
   * module's deferred statics per call; a static completed by an earlier call keeps its index here, so a later
   * call reaching it sees a cross-edge to an already-output SCC (indexed but off the node stack) and ignores it
   * instead of validating and building the static a second time.
   */
  private final Map<String, Integer> tarjanIndex = new HashMap<>();
  private final Map<String, Integer> tarjanLowlink = new HashMap<>();
  private final Set<String> tarjanOnStack = new HashSet<>();
  private final List<String> tarjanNodeStack = new ArrayList<>();
  private int tarjanNextIndex = 0;
  /** Static keys {@link #buildStatic} has built; a second build of one key is a linker defect (XC-1 guard). */
  private final Set<String> builtStatics = new HashSet<>();

  /** {@code files} maps JAR entry names to bytes. */
  public Linker(Map<String, byte[]> files) throws Refused, Json.Refused {
    Map<String, byte[]> classes = new HashMap<>();
    for (Map.Entry<String, byte[]> e : files.entrySet()) {
      String name = e.getKey();
      if (name.endsWith(".class")) {
        classes.put(name.substring(0, name.length() - ".class".length()), e.getValue());
      } else if (name.endsWith(".link.json")) {
        ingestManifest(name, e.getValue());
      }
    }
    this.lazyJar = null;
    this.loader = new Loader(classes);
    for (Map.Entry<String, byte[]> e : classes.entrySet()) {
      classBytesByInternal.put(e.getKey(), e.getValue());
    }
    WiredImage.Image found = null;
    if (files.containsKey(WiredImage.ENTRY)) {
      // Present-but-corrupt refuses (never a silent downgrade); absent
      // keeps the legacy path byte-identical.
      found = WiredImage.parse(files.get(WiredImage.ENTRY));
    }
    this.wired = found;
    indexBindings();
    buildLookupIndexes();
  }

  /**
   * Wave 35D lazy constructor: only the central-directory names are
   * observed (zero entry inflation). Manifest {@code .link.json} names
   * invert to their modules ({@code hs/&lt;unit&gt;/&lt;Mod/Path&gt;} ↔
   * module); the declaring module's manifest is parsed first at link time
   * and imported modules' manifests parse on demand during the
   * reachability walk ({@link #ensureManifestParsed}), so a cold start
   * touches only the reachable modules' manifests (~15–30) instead of all
   * ~205. Filtered prefixes ({@code ghcjvm/rts/*}, {@code NATIVE/*},
   * {@code org/bouncycastle/*}) are never fetched, exactly as the
   * filtered eager reader never inflates them. Entry names that do not
   * invert to a module parse eagerly here (legacy parity). The single
   * shared {@link Loader} materializes in {@link #requireLoader} once
   * planning has fetched exactly the reachable set.
   */
  public Linker(Main.LazyJar lazy) throws Refused, Json.Refused {
    this.lazyJar = lazy;
    this.loader = null;
    List<String> atypical = new ArrayList<>();
    for (String name : lazy.entryNames()) {
      if (!name.endsWith(".link.json") || isSkippedLinkerEntry(name)) {
        continue;
      }
      String module = moduleForManifestPath(name);
      if (module == null) {
        atypical.add(name);
      } else {
        manifestCandidates.computeIfAbsent(module, k -> new ArrayList<>()).add(name);
      }
    }
    atypical.sort(null);
    for (String name : atypical) {
      fetchManifest(name);
    }
    WiredImage.Image found = null;
    if (lazy.contains(WiredImage.ENTRY)) {
      byte[] wiredBytes;
      try {
        wiredBytes = lazy.fetch(WiredImage.ENTRY);
      } catch (java.io.IOException e) {
        throw new Refused("wired-image: cannot read " + WiredImage.ENTRY + ": " + e.getMessage());
      }
      found = WiredImage.parse(wiredBytes);
    }
    this.wired = found;
    indexBindings();
    buildLookupIndexes();
  }

  /** Linker-visible jar entries ({@code .class}, {@code .link.json}, wired image) skip filtered prefixes. */
  private static boolean isSkippedLinkerEntry(String name) {
    return name.startsWith("org/bouncycastle/") || name.startsWith("ghcjvm/rts/") || name.startsWith("NATIVE/");
  }

  /**
   * Wave 35D: invert a manifest entry name to its module ({@code
   * hs/&lt;unit&gt;/&lt;Mod/Path&gt;.link.json} → {@code Mod.Path}), or
   * null when the name does not follow the compiler's layout (parsed
   * eagerly at construction instead).
   */
  private static String moduleForManifestPath(String name) {
    String stem = name.substring(0, name.length() - ".link.json".length());
    if (!stem.startsWith("hs/")) {
      return null;
    }
    String rest = stem.substring("hs/".length());
    int slash = rest.indexOf('/');
    if (slash <= 0 || slash == rest.length() - 1) {
      return null;
    }
    String modPath = rest.substring(slash + 1);
    if (modPath.isEmpty() || modPath.startsWith("/") || modPath.endsWith("/")
        || modPath.contains("//")) {
      return null;
    }
    return modPath.replace('/', '.');
  }

  /**
   * Fetch, parse, and index one manifest entry (shared by the atypical
   * eager path and every on-demand fetch). Records the exact bytes for
   * wired-image digest verification and emission.
   */
  private void fetchManifest(String name) throws Refused, Json.Refused {
    if (!fetchedManifests.add(name)) {
      return;
    }
    byte[] bytes;
    try {
      bytes = lazyJar.fetch(name);
    } catch (java.io.IOException e) {
      throw new Json.Refused(name + ": cannot read manifest: " + e.getMessage());
    }
    String module = ingestManifest(name, bytes);
    indexManifest(module);
    // Incremental OPT-14 lookup indexing for this module's bindings (the
    // bulk buildLookupIndexes ran over the empty map at construction).
    for (Binding b : bindings.values()) {
      if (b.module().equals(module)) {
        indexBindingLookups(b);
      }
    }
  }

  /**
   * Wave 35D: parse one module's manifest on demand (no-op when already
   * parsed). All still-unfetched candidates for the module are fetched
   * together so the shared ingest keeps the legacy duplicate-manifest
   * refusal. Returns false when the jar carries no manifest for the
   * module (callers refuse exactly as before). Manifests of modules the
   * reachability walk never touches are never inflated or parsed.
   */
  private boolean ensureManifestParsed(String module) throws Refused, Json.Refused {
    if (manifests.containsKey(module)) {
      return true;
    }
    if (lazyJar == null || allManifestsParsed) {
      return false;
    }
    List<String> candidates = manifestCandidates.get(module);
    if (candidates == null) {
      return false;
    }
    for (String name : candidates) {
      fetchManifest(name);
    }
    return manifests.containsKey(module);
  }

  /**
   * Wave 35D: parse every module in the wired image's module table (a
   * no-op without one). Bounds the FFI foreign-export discovery scan to
   * the build-time reachable set instead of all ~205 jar manifests.
   */
  private void ensureWiredModulesParsed() throws Refused, Json.Refused {
    if (wired == null || lazyJar == null) {
      return;
    }
    for (String module : wired.modules()) {
      ensureManifestParsed(module);
    }
  }

  /**
   * Wave 35D FFI fallback (unwired jars only): parse every remaining
   * manifest so the foreign-export discovery scan observes the same
   * universe as the eager constructor. Wired jars never take this path
   * (bounded by {@link #ensureWiredModulesParsed}); non-FFI links never
   * parse beyond the reachable set.
   */
  private void ensureAllManifestsParsed() throws Refused, Json.Refused {
    if (allManifestsParsed || lazyJar == null) {
      return;
    }
    List<String> pending = new ArrayList<>();
    for (List<String> candidates : manifestCandidates.values()) {
      for (String name : candidates) {
        if (!fetchedManifests.contains(name)) {
          pending.add(name);
        }
      }
    }
    pending.sort(null);
    for (String name : pending) {
      fetchManifest(name);
    }
    allManifestsParsed = true;
  }

  /**
   * Parse and validate one link manifest (format/version/ABI/duplicate
   * checks identical to the original constructor inline path). Records the
   * exact bytes for wired-image digest verification and emission. Returns
   * the declared module for incremental indexing.
   */
  private String ingestManifest(String name, byte[] bytes) throws Refused, Json.Refused {
    Object parsed;
    try {
      parsed = Json.parse(bytes, Json.MAX_MANIFEST_DEPTH);
    } catch (Json.Refused r) {
      throw new Json.Refused(name + ": " + r.getMessage());
    }
    Map<String, Object> m = Json.obj(parsed, name);
    if (!"ghc-jvm-link".equals(m.get("format")) || !Integer.valueOf(2).equals(m.get("version"))) {
      throw new Refused(name + ": not a version 2 link manifest");
    }
    if (!Abi.RTS_ABI.equals(m.get("rts_abi"))) {
      throw new Refused(name + ": built for RTS ABI " + m.get("rts_abi") + ", this runtime is " + Abi.RTS_ABI);
    }
    String module = Json.str(m.get("module"), "module");
    // FE-08: a second manifest for the same module silently overwrote the first.
    if (manifests.containsKey(module)) {
      throw new Refused(name + ": duplicate manifest for module " + module);
    }
    manifests.put(module, m);
    linkJsonByModule.put(module, bytes);
    return module;
  }

  /** Build the binding and constructor indexes from ingested manifests. */
  private void indexBindings() throws Refused, Json.Refused {
    for (Map.Entry<String, Map<String, Object>> e : manifests.entrySet()) {
      indexManifest(e.getKey());
    }
  }

  /**
   * Wave 35D: index one ingested manifest's bindings and constructors
   * (shared by the eager full index and every on-demand fetch).
   */
  private void indexManifest(String module) throws Refused, Json.Refused {
    Map<String, Object> manifest = manifests.get(module);
    {
      for (Object b : Json.arr(manifest.get("bindings"), "bindings")) {
        Map<String, Object> bm = Json.obj(b, "binding");
        Object idRaw = bm.get("id");
        // N3: missing id must be Refused, not IllegalArgumentException from Json.render(null).
        if (idRaw == null) {
          throw new Refused("binding in module " + module + " is missing id");
        }
        Map<String, Object> idObj = Json.obj(idRaw, "id");
        // N1: binding identity module must match the declaring manifest.
        // H0: GHC's root-main binder (:Main.main) is inserted into the main
        // module, so its identity module is :Main while the manifest module is
        // Main (or whatever -main-is names). Same exception as validator V3.2.
        if (!module.equals(idObj.get("module")) && !rootMain(manifest, idObj)) {
          throw new Refused("binding " + pretty(idRaw) + " is declared in module " + module
              + " but names module " + idObj.get("module"));
        }
        String bk = key(idRaw);
        // FE-08: duplicate binding entries silently overwrote.
        if (bindings.containsKey(bk)) {
          throw new Refused("duplicate binding " + pretty(idRaw));
        }
        bindings.put(bk, new Binding(module, bm));
      }
      for (Object c : Json.arr(manifest.get("constructors"), "constructors")) {
        Map<String, Object> cm = Json.obj(c, "constructor");
        // D-182: a missing constructor id must be Refused, never
        // IllegalArgumentException from Json.render(null) — matching the
        // binding-id check above.
        Object constructorIdRaw = cm.get("id");
        if (constructorIdRaw == null) {
          throw new Refused("constructor in module " + module + " is missing id");
        }
        String k = key(constructorIdRaw);
        List<Object> reps = Json.arr(cm.get("field_reps"), "field_reps");
        int tag = Json.num(cm.get("tag"), "tag");
        Info prior = constructors.get(k);
        if (prior != null && (prior.tag != tag || !constructorReps.get(k).equals(reps))) {
          throw new Refused("constructor " + pretty(cm.get("id")) + " is described two different ways");
        }
        if (prior == null) {
          byte[] rb = new byte[reps.size()];
          String[] sem = new String[reps.size()];
          for (int i = 0; i < rb.length; i++) {
            String rep = Json.str(reps.get(i), "rep");
            rb[i] = repCode(rep);
            sem[i] = rep;
          }
          // Retain the EXACT manifest strings as additive semantic tags
          // (lane bytes unchanged); link-time descriptors thus carry
          // closure-vs-payload meaning for size accounting.
          Info fresh = Info.constructor(pretty(cm.get("id")), tag, rb, sem);
          constructors.put(k, fresh);
          // S3: feed link-current IS/IP/IN descriptors to BigNatOps.
          BigNatOps.noteConstructorInfo(fresh);
          constructorReps.put(k, reps);
          attachHeapInfo(fresh, cm);
        }
      }
    }
  }

  /**
   * OPT-14: index exported bindings once at construction. Structured keys
   * (never NUL-delimited strings) so embedded {@code \u0000} can never
   * collide. Every {@code $fstableZC} binding reaches
   * {@link #fstableExports}, even on duplicate {@code (module, name)}.
   */
  private void buildLookupIndexes() throws Json.Refused {
    for (Binding b : bindings.values()) {
      indexBindingLookups(b);
    }
  }

  /**
   * Wave 35D: OPT-14 lookup indexing for one binding (shared by the bulk
   * construction index and incremental on-demand fetches).
   */
  private void indexBindingLookups(Binding b) throws Json.Refused {
    {
      Map<String, Object> id;
      try {
        id = Json.obj(b.entry().get("id"), "id");
      } catch (Json.Refused unparseable) {
        return;
      }
      boolean hasOrd = id.containsKey("ord");
      Object modObj = id.get("module");
      Object nameObj = id.get("name");
      if (!hasOrd && modObj instanceof String idMod && nameObj instanceof String idName) {
        if (b.module().equals(idMod)) {
          EntryKey ek = new EntryKey(idMod, idName);
          if (!ambiguousEntries.contains(ek)) {
            Binding prior = entryIndex.putIfAbsent(ek, b);
            if (prior != null && prior != b) {
              entryIndex.remove(ek);
              ambiguousEntries.add(ek);
            }
          }
        }
      }
      Object entObj = id.get("entity");
      Object unitObj = id.get("unit");
      Object nsObj = id.get("ns");
      if (!hasOrd
          && modObj instanceof String idMod2
          && nameObj instanceof String idName2
          && entObj instanceof String ent
          && unitObj instanceof String unit
          && nsObj instanceof String ns) {
        RootKey rk = new RootKey(b.module(), ent, unit, idMod2, idName2, ns);
        rootIndex.putIfAbsent(rk, b);
      }
      if (nameObj instanceof String nm && nm.startsWith("$fstableZC")) {
        fstableExports.add(b);
      }
    }
  }

  /** OPT-14: memoized {@link #prettyKey} (parse once per distinct key per Linker). */
  private String prettyCached(String k) {
    String hit = prettyCache.get(k);
    if (hit != null) {
      return hit;
    }
    String rendered = prettyKey(k);
    prettyCache.put(k, rendered);
    return rendered;
  }

  /** Find the exported binding {@code module.name} (no ord), or null when absent. */
  private Binding findEntry(String module, String name) throws Refused, Json.Refused {
    // Wave 35D: the entry module's manifest parses on demand (no-op when
    // already parsed); unreachable modules' manifests are never touched.
    ensureManifestParsed(module);
    // OPT-14: O(1) index probe; misses and unindexable shapes fall back to
    // the legacy scan so behavior is identical.
    EntryKey ek = new EntryKey(module, name);
    if (ambiguousEntries.contains(ek)) {
      throw new Refused("ambiguous entry " + module + "." + name);
    }
    Binding indexed = entryIndex.get(ek);
    if (indexed != null) {
      return indexed;
    }
    Binding entry = null;
    for (Map.Entry<String, Binding> e : bindings.entrySet()) {
      Map<String, Object> id = Json.obj(e.getValue().entry().get("id"), "id");
      // Identity module, not only the manifest module. A Hello document holds
      // both Main.main and :Main.main; the launcher asks for Main.main.
      if (e.getValue().module().equals(module)
          && module.equals(id.get("module"))
          && name.equals(id.get("name"))
          && !id.containsKey("ord")) {
        if (entry != null) {
          throw new Refused("ambiguous entry " + module + "." + name);
        }
        entry = e.getValue();
      }
    }
    return entry;
  }

  /**
   * Find the binding with the EXACT recorded root identity declared in
   * the given manifest module (Goal 0028 packaging): unit, module,
   * name, and ns must match, neither side may carry {@code ord}, and
   * the binding's declaring manifest module must equal {@code
   * declaringModule}. No numbered-inference, no refs scanning: the
   * recorded identity pair IS the proof. Null when absent.
   */
  private Binding findRoot(Map<String, Object> rootId, String declaringModule)
      throws Refused, Json.Refused {
    // Wave 35D: the declaring module's manifest parses first (no-op when
    // already parsed); unreachable modules' manifests are never touched.
    ensureManifestParsed(declaringModule);
    // OPT-14: O(1) index probe for fully-string identities; anything else
    // (ords, non-strings, unindexable shapes) uses the legacy scan.
    if (!rootId.containsKey("ord")
        && rootId.get("entity") instanceof String rEnt
        && rootId.get("unit") instanceof String rUnit
        && rootId.get("module") instanceof String rMod
        && rootId.get("name") instanceof String rName
        && rootId.get("ns") instanceof String rNs) {
      Binding indexed =
          rootIndex.get(new RootKey(declaringModule, rEnt, rUnit, rMod, rName, rNs));
      if (indexed != null) {
        return indexed;
      }
    }
    for (Map.Entry<String, Binding> e : bindings.entrySet()) {
      if (!e.getValue().module().equals(declaringModule)) {
        continue;
      }
      Map<String, Object> id = Json.obj(e.getValue().entry().get("id"), "id");
      if (id.containsKey("ord") || rootId.containsKey("ord")) {
        continue;
      }
      if (strEq(id.get("entity"), rootId.get("entity"))
          && strEq(id.get("unit"), rootId.get("unit"))
          && strEq(id.get("module"), rootId.get("module"))
          && strEq(id.get("name"), rootId.get("name"))
          && strEq(id.get("ns"), rootId.get("ns"))) {
        return e.getValue();
      }
    }
    return null;
  }

  private static boolean strEq(Object a, Object b) {
    return a != null && a.equals(b);
  }

  /** True when the jar metadata exports binding {@code module.name} (no ord). */
  public boolean hasBinding(String module, String name) throws Json.Refused {
    try {
      return findEntry(module, name) != null;
    } catch (Refused ambiguous) {
      return true;
    }
  }

  /** Check a resolved entry's function kind and call shape. */
  private void checkEntryShape(
      Binding entry, String module, String name, int arity,
      List<String> argReps, List<String> resultReps) throws Refused, Json.Refused {
    Map<String, Object> e = entry.entry();
    if (!"function".equals(e.get("kind"))) {
      throw new Refused("entry " + module + "." + name + " is not a function");
    }
    if (Json.num(e.get("arity"), "arity") != arity || !Json.arr(e.get("arg_reps"), "arg_reps").equals(List.copyOf(argReps))) {
      throw new Refused("entry " + module + "." + name + " must take " + arity + " argument(s) of " + argReps + ", it takes " + e.get("arg_reps"));
    }
    Object result = e.get("result_reps");
    if (result == null || !Json.arr(result, "result_reps").equals(List.copyOf(resultReps))) {
      throw new Refused("entry " + module + "." + name + " must return " + resultReps + ", it returns "
          + (result == null ? "an unrecorded representation" : result));
    }
  }

  /** Link the program whose entry is {@code module.name} and return the entry Info. */
  public Info link(String module, String name, int arity, List<String> argReps, List<String> resultReps)
      throws Refused, Loader.Rejected, Json.Refused {
    Binding entry = findEntry(module, name);
    if (entry == null) {
      throw new Refused("no exported binding " + module + "." + name);
    }
    String entryKey = key(entry.entry().get("id"));
    reach(entryKey);
    checkEntryShape(entry, module, name, arity, argReps, resultReps);
    Map<String, Object> e = entry.entry();
    plan(module);
    // W15-4: scope the eager set after planning (no-op when lazy is off).
    beginLazyScope(List.of(module));
    // W15-FIX3: drop any prior linker's demand hook before opening this
    // link's CAF stage (mirrors the per-new-link foreign-export reset), so
    // initial export registration cannot re-enter a stale hook.
    MallocOps.clearDemandMaterializer();
    Code entryCode;
    CafRegistry.beginLinkStage();
    try {
      entryCode = instance(module);
      fillCafs();
      CafRegistry.commitLinkStage();
    } catch (Throwable t) {
      CafRegistry.abortLinkStageIfActive();
      throw t;
    }
    checkFormalArity();
    // W15-FIX3: arm only after commit (plus validation) completes.
    armDemandHookIfDeferred();
    return entryCode.info(Json.num(e.get("label"), "label"));
  }

  /**
   * Link the program whose entry is {@code module.name} plus an optional
   * second root, with UNION reachability in a single plan/instantiate/fill
   * pass, and return both Infos (the second is null when its binding is
   * absent from the jar metadata). One program, one session, shared CAFs:
   * the two roots must never be linked by separate {@link #link} calls
   * (re-instantiation trips double-build guards and drops newly reachable
   * state). A present-but-broken second root (wrong shape, refused
   * dependencies) refuses the launch like the main entry does; only true
   * metadata absence skips.
   */
  private static final String[][] RTS_EXCEPTION_CAFS = {
    {"GHC.Internal.Exception.Type", "underflowException"},
    {"GHC.Internal.Exception.Type", "overflowException"},
    {"GHC.Internal.Exception.Type", "divZeroException"},
    {"GHC.Internal.Control.Exception.Base", "nonTermination"},
    {"GHC.Internal.IO.Exception", "stackOverflow"},
    {"GHC.Internal.IO.Exception", "heapOverflow"},
    {"GHC.Internal.IO.Exception", "allocationLimitExceeded"},
    {"GHC.Internal.IO.Exception", "blockedIndefinitelyOnMVar"},
    {"GHC.Internal.IO.Exception", "blockedIndefinitelyOnSTM"},
  };

  private List<Binding> reachExtraExceptionRoots(List<String> startModules)
      throws Refused, Json.Refused {
    if (!Boolean.getBoolean("ghcjvm.allowUserFfi")) {
      return List.of();
    }
    // Wave 35D: bound the foreign-export discovery universe before
    // scanning. Wired jars parse exactly the build-time reachable set;
    // unwired jars keep the legacy full parse (same refusal universe).
    if (wired != null) {
      ensureWiredModulesParsed();
    } else {
      ensureAllManifestsParsed();
    }
    List<Binding> found = new ArrayList<>();
    for (String[] pair : RTS_EXCEPTION_CAFS) {
      Binding b = findEntry(pair[0], pair[1]);
      if (b != null && "caf".equals(b.entry().get("kind"))) {
        reach(key(b.entry().get("id")));
        if (!startModules.contains(b.module())) {
          startModules.add(b.module());
        }
        found.add(b);
      }
    }
    // OPT-14: scan only the pre-indexed $fstableZC exports, not all bindings.
    // D-084: only the exact "base" unit or a versioned "base-" unit is the
    // base library; "base64"/"basement" prefixes must not be skipped.
    for (Binding b : fstableExports) {
      Map<String, Object> id = Json.obj(b.entry().get("id"), "id");
      Object nmObj = id.get("name");
      if (!(nmObj instanceof String nm) || !nm.startsWith("$fstableZC") || id.containsKey("ord")) {
        continue;
      }
      String unit = String.valueOf(id.get("unit"));
      if ("ghc-internal".equals(unit) || "base".equals(unit) || unit.startsWith("base-")) {
        continue;
      }
      Object kind = b.entry().get("kind");
      if ("function".equals(kind) || "caf".equals(kind)) {
        reach(key(b.entry().get("id")));
        if (!startModules.contains(b.module())) {
          startModules.add(b.module());
        }
        found.add(b);
      }
    }
    return found;
  }

  private void registerExtraExceptionRoots(List<Binding> extras)
      throws Refused, Loader.Rejected, Json.Refused {
    if (Boolean.getBoolean("ghcjvm.allowUserFfi")) {
      MallocOps.clearForeignExports();
    }
    for (Binding b : extras) {
      registerOneExtra(b);
    }
  }

  /**
   * Register one auxiliary extra root (W15-4 extraction of the former
   * {@link #registerExtraExceptionRoots} loop body, shared with the lazy
   * auxiliary wave). Unchanged semantics: CAF cells register under the
   * defining key, fstable functions register their owner's info.
   */
  private void registerOneExtra(Binding b) throws Refused, Loader.Rejected, Json.Refused {
    Map<String, Object> id = Json.obj(b.entry().get("id"), "id");
    String nm = String.valueOf(id.get("name"));
    String k = key(b.entry().get("id"));
    int label = Json.num(b.entry().get("label"), "label");
    Object kind = b.entry().get("kind");
    if ("caf".equals(kind)) {
      Object cell = cafCell("rts extra root " + b.module(), b.module(), k, label);
      if (nm.startsWith("$fstableZC")) {
        MallocOps.registerForeignExport(nm, cell);
      }
    } else if ("function".equals(kind) && nm.startsWith("$fstableZC")) {
      Code code = instances.get(b.module());
      if (code == null) {
        throw new Refused("foreign export module " + b.module() + " not instantiated");
      }
      MallocOps.registerForeignExport(nm, code.info(label));
    }
  }

  /**
   * W15-FIX2 P1: stage one auxiliary extra root without publishing to
   * {@code MallocOps}. Mirrors {@link #registerOneExtra} resolution (CAF
   * cells stage into the active {@link CafRegistry} link stage; function
   * infos resolve from the owner's instance) but collects the
   * {@code (exportName, closure)} pair into {@code staged} instead of
   * calling {@code MallocOps.registerForeignExport}. The caller publishes
   * the staged pairs only after formal-arity validation and CAF commit have
   * succeeded, so a failed cold-shard batch publishes zero exports.
   */
  private void stageOneExtra(Binding b, Map<String, Object> staged)
      throws Refused, Loader.Rejected, Json.Refused {
    Map<String, Object> id = Json.obj(b.entry().get("id"), "id");
    String nm = String.valueOf(id.get("name"));
    String k = key(b.entry().get("id"));
    int label = Json.num(b.entry().get("label"), "label");
    Object kind = b.entry().get("kind");
    if ("caf".equals(kind)) {
      Object cell = cafCell("rts extra root " + b.module(), b.module(), k, label);
      if (nm.startsWith("$fstableZC")) {
        staged.put(nm, cell);
      }
    } else if ("function".equals(kind) && nm.startsWith("$fstableZC")) {
      Code code = instances.get(b.module());
      if (code == null) {
        throw new Refused("foreign export module " + b.module() + " not instantiated");
      }
      Info info;
      try {
        info = code.info(label);
      } catch (RuntimeException e) {
        throw new Refused("foreign export " + nm + " has no Info at label " + label);
      }
      if (info == null) {
        throw new Refused("foreign export " + nm + " has no Info at label " + label);
      }
      staged.put(nm, info);
    }
  }

  /**
   * Scope auxiliary registration to the lazy mode (W15-4). Eager mode keeps
   * the exact {@link #registerExtraExceptionRoots} behavior. Lazy mode
   * clears foreign exports once at initial link (as before), registers
   * extras whose owner is already materialized, and stashes the rest in
   * {@link #pendingAuxExtras} for {@link #materializeAuxiliary}.
   *
   * <p>W15-FIX3: never touches the {@code MallocOps} demand hook. The caller
   * clears any prior linker's hook before {@link CafRegistry#beginLinkStage}
   * and arms this linker's hook only after CAF commit plus export
   * registration complete, so an initial {@code registerForeignExport}
   * inside the stage cannot re-enter a stale hook.
   */
  private void registerAuxExtras(List<Binding> extras)
      throws Refused, Loader.Rejected, Json.Refused {
    if (lazyEager == null) {
      registerExtraExceptionRoots(extras);
      return;
    }
    if (Boolean.getBoolean("ghcjvm.allowUserFfi")) {
      MallocOps.clearForeignExports();
    }
    for (Binding b : extras) {
      if (instances.containsKey(b.module())) {
        registerOneExtra(b);
      } else {
        pendingAuxExtras.add(b);
      }
    }
  }

  /**
   * Whether a stashed auxiliary binding would publish a {@code foreign export}
   * into {@code MallocOps} (mirrors {@link #registerOneExtra}: CAF or
   * function roots named {@code $fstableZC*}). Pure-Haskell auxiliaries return
   * false. Never throws: an unparseable id is not a foreign export.
   */
  private static boolean isForeignExportExtra(Binding b) {
    try {
      Object kind = b.entry().get("kind");
      if (!("function".equals(kind) || "caf".equals(kind))) {
        return false;
      }
      Object idObj = b.entry().get("id");
      if (!(idObj instanceof Map<?, ?> id)) {
        return false;
      }
      Object nm = id.get("name");
      return nm instanceof String s && s.startsWith("$fstableZC");
    } catch (RuntimeException e) {
      return false;
    }
  }

  /**
   * W15-FIX2 P2: true when any deferred cold shard declares a {@code foreign
   * export} (either a deferred module binding or a stashed auxiliary extra).
   * Pure-Haskell cold shards without {@code foreignExports} return false, so
   * native-library stub binding can skip demand materialization entirely.
   */
  public synchronized boolean deferredHasForeignExports() {
    if (auxMaterializeFailure != null) {
      return true;
    }
    Set<String> deferred = deferredShards();
    if (!deferred.isEmpty()) {
      for (Binding b : bindings.values()) {
        if (deferred.contains(b.module()) && isForeignExportExtra(b)) {
          return true;
        }
      }
    }
    for (Binding b : pendingAuxExtras) {
      if (isForeignExportExtra(b)) {
        return true;
      }
    }
    return false;
  }

  /** Rethrow the latched auxiliary failure, preserving its original type. */
  private void rethrowLatchedAuxFailure() throws Refused, Loader.Rejected, Json.Refused {
    Throwable t = auxMaterializeFailure;
    if (t instanceof Refused r) {
      throw r;
    }
    if (t instanceof Loader.Rejected r) {
      throw r;
    }
    if (t instanceof Json.Refused r) {
      throw r;
    }
    if (t instanceof RuntimeException r) {
      throw r;
    }
    if (t instanceof Error e) {
      throw e;
    }
    throw new IllegalStateException("REFUSED: deferred shard materialization failed", t);
  }

  /**
   * P2: arm the thread-safe demand-materialization callback in {@code
   * MallocOps} while deferred cold shards exist, so a {@code foreign export}
   * lookup that misses demand-materializes its owner and retries. The hook
   * holds only a {@link java.lang.ref.WeakReference} to this linker, so it
   * never retains guest statics; it disarms itself once nothing is deferred.
   *
   * <p>W15-FIX2: fail-closed. Hook failures (including a latched {@link
   * Refused} from a bad cold-shard manifest) propagate as unchecked {@code
   * IllegalStateException("REFUSED: ...")} so {@code MallocOps} executes
   * nothing and refuses loudly. The hook demand-materializes only the
   * export-owning deferred shards (plus their plan closure), leaving
   * pure-Haskell cold shards deferred; a universe with no deferred foreign
   * exports is a no-op.
   */
  private void armDemandHookIfDeferred() {
    if (!isLazyShards() || deferredShards().isEmpty() && pendingAuxExtras.isEmpty()) {
      MallocOps.clearDemandMaterializer();
      return;
    }
    java.lang.ref.WeakReference<Linker> weak = new java.lang.ref.WeakReference<>(this);
    MallocOps.setDemandMaterializer(() -> {
      Linker l = weak.get();
      if (l == null) {
        MallocOps.clearDemandMaterializer();
        return false;
      }
      try {
        if (!l.deferredHasForeignExports()) {
          return false;
        }
        l.materializeDeferredForeignExports();
        return true;
      } catch (RuntimeException e) {
        throw e;
      } catch (Error e) {
        throw e;
      } catch (Exception e) {
        throw new IllegalStateException("REFUSED: " + e.getMessage(), e);
      } finally {
        try {
          if (l.deferredShards().isEmpty() && l.pendingAuxExtras.isEmpty()) {
            MallocOps.clearDemandMaterializer();
          }
        } catch (Throwable ignored) {
        }
      }
    });
  }

  public Info[] linkUnion(
      String module, String name, int arity, List<String> argReps, List<String> resultReps,
      String module2, String name2, int arity2, List<String> argReps2, List<String> resultReps2)
      throws Refused, Loader.Rejected, Json.Refused {
    Binding entry = findEntry(module, name);
    if (entry == null) {
      throw new Refused("no exported binding " + module + "." + name);
    }
    if ("caf".equals(entry.entry().get("kind"))
        && arity == 1 && argReps.isEmpty() && List.of("lifted").equals(resultReps)) {
      // O0 entries are genuine updatable CAFs, not functions — the same shape
      // the packaged path accepts in linkRoot. Execution goes through the
      // CAF-entry adapter (force under update frames, then void-apply the
      // resulting IO action); the union second root keeps its function-shape
      // check below.
      return linkCafUnion(entry, module, name,
          module2, name2, arity2, argReps2, resultReps2);
    }
    Binding second = findEntry(module2, name2);
    String entryKey = key(entry.entry().get("id"));
    reach(entryKey);
    checkEntryShape(entry, module, name, arity, argReps, resultReps);
    if (second != null) {
      checkEntryShape(second, module2, name2, arity2, argReps2, resultReps2);
      reach(key(second.entry().get("id")));
    }
    Map<String, Object> e = entry.entry();
    List<String> starts = new ArrayList<>();
    starts.add(module);
    if (second != null) {
      starts.add(second.module());
    }
    List<Binding> extraExc = reachExtraExceptionRoots(starts);
    planStarts(starts);
    // W15-4: eager = entry closure plus the returned secondary root's
    // closure (no-op when lazy is off).
    if (second != null) {
      beginLazyScope(List.of(module, second.module()));
    } else {
      beginLazyScope(List.of(module));
    }
    // W15-FIX3: drop any prior linker's demand hook before opening this
    // link's CAF stage (mirrors the per-new-link foreign-export reset), so
    // initial export registration cannot re-enter a stale hook.
    MallocOps.clearDemandMaterializer();
    Code entryCode;
    CafRegistry.beginLinkStage();
    try {
      entryCode = instance(module);
      fillCafs();
      registerAuxExtras(extraExc);
      CafRegistry.commitLinkStage();
    } catch (Throwable t) {
      CafRegistry.abortLinkStageIfActive();
      throw t;
    }
    checkFormalArity();
    // W15-FIX3: arm only after commit and export registration complete.
    armDemandHookIfDeferred();
    Info first = entryCode.info(Json.num(e.get("label"), "label"));
    if (second == null) {
      return new Info[] {first, null};
    }
    Code code2 = instances.get(second.module());
    if (code2 == null) {
      throw new Refused("entry " + module2 + "." + name2 + " module not instantiated");
    }
    return new Info[] {first, code2.info(Json.num(second.entry().get("label"), "label"))};
  }

  /**
   * Union-link variant of {@link #linkCafRoot} for the unpackaged
   * {@code --io} path: the entry is a genuine updatable CAF (typical -O0
   * program roots such as {@code main = print x}), the second root keeps
   * its caller-supplied function shape. Entry execution — force under
   * update frames, then void-apply the resulting IO action — is the
   * shared {@code CafEntryOps} adapter, never a silent mis-link.
   */
  private Info[] linkCafUnion(
      Binding entry, String module, String name,
      String module2, String name2, int arity2, List<String> argReps2, List<String> resultReps2)
      throws Refused, Loader.Rejected, Json.Refused {
    Binding second = findEntry(module2, name2);
    String entryKey = key(entry.entry().get("id"));
    reach(entryKey);
    if (second != null) {
      checkEntryShape(second, module2, name2, arity2, argReps2, resultReps2);
      reach(key(second.entry().get("id")));
    }
    List<String> starts = new ArrayList<>();
    starts.add(module);
    if (second != null) {
      starts.add(second.module());
    }
    List<Binding> extraExc = reachExtraExceptionRoots(starts);
    planStarts(starts);
    // W15-4: eager = entry closure plus the returned secondary root's
    // closure (no-op when lazy is off).
    if (second != null) {
      beginLazyScope(List.of(entry.module(), second.module()));
    } else {
      beginLazyScope(List.of(entry.module()));
    }
    // W15-FIX3: drop any prior linker's demand hook before opening this
    // link's CAF stage (mirrors the per-new-link foreign-export reset), so
    // initial export registration cannot re-enter a stale hook.
    MallocOps.clearDemandMaterializer();
    CafRegistry.beginLinkStage();
    try {
      instance(entry.module());
      fillCafs();
      registerAuxExtras(extraExc);
      CafRegistry.commitLinkStage();
    } catch (Throwable t) {
      CafRegistry.abortLinkStageIfActive();
      throw t;
    }
    checkFormalArity();
    // W15-FIX3: arm only after commit and export registration complete.
    armDemandHookIfDeferred();
    int label = Json.num(entry.entry().get("label"), "label");
    Object cell = cafCell(
        "program entry " + module + "." + name, entry.module(), entryKey, label);
    if (!(cell instanceof Thunk)) {
      throw new Refused("program entry " + module + "." + name
          + " has a non-thunk registry resident: "
          + cell.getClass().getName());
    }
    Info first = CafEntryOps.entry(
        cell, "program entry " + module + "." + name);
    if (second == null) {
      return new Info[] {first, null};
    }
    Code code2 = instances.get(second.module());
    if (code2 == null) {
      throw new Refused("entry " + module2 + "." + name2 + " module not instantiated");
    }
    return new Info[] {first, code2.info(Json.num(second.entry().get("label"), "label"))};
  }

  /**
   * Link the program whose entry is the recorded root identity declared
   * in the given manifest module (Goal 0028 packaging), with UNION
   * reachability over the optional compiled flush root in a single
   * pass, and return both Infos (the second is null when its binding
   * is absent). The root is GHC's exact main identity (e.g. {@code
   * :Main.main}, no ord) resolved by {@link #findRoot} — never
   * numbered-inference, never refs scanning. Planning and
   * instantiation use the resolved binding's declaring module. The
   * root must be a non-refused function of formal arity 1 with no
   * physical args and one lifted result (the actual GHC runMainIO
   * wrapper shape); the existing wrapper is reused, never rewrapped.
   */
  public Info[] linkRoot(
      Map<String, Object> rootId, String declaringModule,
      int arity, List<String> argReps, List<String> resultReps)
      throws Refused, Loader.Rejected, Json.Refused {
    Binding entry = findRoot(rootId, declaringModule);
    if (entry == null) {
      throw new Refused(
          "no exported root binding " + pretty(rootId) + " declared in " + declaringModule);
    }
    if ("caf".equals(entry.entry().get("kind"))
        && arity == 1 && argReps.isEmpty() && List.of("lifted").equals(resultReps)) {
      // O0 roots are genuine updatable CAFs, not functions. The compiler
      // records them truthfully; EXECUTION goes through the CAF-entry
      // adapter (force under update frames, then void-apply the
      // resulting IO action) — never a silent mis-link, never a
      // numbered-alias guess.
      return linkCafRoot(entry, rootId, declaringModule);
    }
    Binding second = findEntry("GHC.Internal.TopHandler", "flushStdHandles");
    String entryKey = key(entry.entry().get("id"));
    reach(entryKey);
    Map<String, Object> id = Json.obj(entry.entry().get("id"), "id");
    String rm = String.valueOf(id.get("module"));
    String rn = String.valueOf(id.get("name"));
    checkEntryShape(entry, rm, rn, arity, argReps, resultReps);
    if (second != null) {
      checkEntryShape(second, "GHC.Internal.TopHandler", "flushStdHandles", 1,
          List.of(), List.of("lifted"));
      reach(key(second.entry().get("id")));
    }
    Map<String, Object> e = entry.entry();
    List<String> starts = new ArrayList<>();
    starts.add(entry.module());
    if (second != null) {
      starts.add(second.module());
    }
    List<Binding> extraExc = reachExtraExceptionRoots(starts);
    planStarts(starts);
    // W15-4: eager = entry closure plus the returned secondary root's
    // closure (no-op when lazy is off).
    if (second != null) {
      beginLazyScope(List.of(entry.module(), second.module()));
    } else {
      beginLazyScope(List.of(entry.module()));
    }
    // W15-FIX3: drop any prior linker's demand hook before opening this
    // link's CAF stage (mirrors the per-new-link foreign-export reset), so
    // initial export registration cannot re-enter a stale hook.
    MallocOps.clearDemandMaterializer();
    Code entryCode;
    CafRegistry.beginLinkStage();
    try {
      entryCode = instance(entry.module());
      fillCafs();
      registerAuxExtras(extraExc);
      CafRegistry.commitLinkStage();
    } catch (Throwable t) {
      CafRegistry.abortLinkStageIfActive();
      throw t;
    }
    checkFormalArity();
    // W15-FIX3: arm only after commit and export registration complete.
    armDemandHookIfDeferred();
    Info first = entryCode.info(Json.num(e.get("label"), "label"));
    if (second == null) {
      return new Info[] {first, null};
    }
    Code code2 = instances.get(second.module());
    if (code2 == null) {
      throw new Refused("flushStdHandles module not instantiated");
    }
    return new Info[] {first, code2.info(Json.num(second.entry().get("label"), "label"))};
  }

  /**
   * Link the program whose entry is the resolved genuine updatable CAF root
   * (Goal 0028 O0 packaging): the SAME union plan/instantiate/fill pass as
   * function roots ({@link #linkRoot}), then the registry cell for the
   * resolved owner/root drives a {@link CafEntryOps} startup {@link Info}
   * that forces the cell (explicit-stack UPDATE semantics, evaluation once)
   * and void-applies the forced IO action (action on every run). The cell
   * is the canonical registry resident (shared with every other reference
   * to this CAF, including the own-CAF slot fill); no duplicate cell is
   * allocated. A non-thunk resident or a missing label refuses loudly.
   */
  private Info[] linkCafRoot(
      Binding entry, Map<String, Object> rootId, String declaringModule)
      throws Refused, Loader.Rejected, Json.Refused {
    Binding second = findEntry("GHC.Internal.TopHandler", "flushStdHandles");
    String entryKey = key(entry.entry().get("id"));
    reach(entryKey);
    if (second != null) {
      checkEntryShape(second, "GHC.Internal.TopHandler", "flushStdHandles", 1,
          List.of(), List.of("lifted"));
      reach(key(second.entry().get("id")));
    }
    List<String> starts = new ArrayList<>();
    starts.add(entry.module());
    if (second != null) {
      starts.add(second.module());
    }
    List<Binding> extraExc = reachExtraExceptionRoots(starts);
    planStarts(starts);
    // W15-4: eager = entry closure plus the returned secondary root's
    // closure (no-op when lazy is off).
    if (second != null) {
      beginLazyScope(List.of(entry.module(), second.module()));
    } else {
      beginLazyScope(List.of(entry.module()));
    }
    // W15-FIX3: drop any prior linker's demand hook before opening this
    // link's CAF stage (mirrors the per-new-link foreign-export reset), so
    // initial export registration cannot re-enter a stale hook.
    MallocOps.clearDemandMaterializer();
    CafRegistry.beginLinkStage();
    try {
      instance(entry.module());
      fillCafs();
      registerAuxExtras(extraExc);
      CafRegistry.commitLinkStage();
    } catch (Throwable t) {
      CafRegistry.abortLinkStageIfActive();
      throw t;
    }
    checkFormalArity();
    // W15-FIX3: arm only after commit and export registration complete.
    armDemandHookIfDeferred();
    int label = Json.num(entry.entry().get("label"), "label");
    Object cell = cafCell(
        "program entry root " + pretty(rootId), entry.module(), entryKey, label);
    if (!(cell instanceof Thunk)) {
      throw new Refused("program entry root " + pretty(rootId) + " declared in "
          + declaringModule + " has a non-thunk registry resident: "
          + cell.getClass().getName());
    }
    Info first = CafEntryOps.entry(
        cell, pretty(rootId) + " declared in " + declaringModule);
    if (second == null) {
      return new Info[] {first, null};
    }
    Code code2 = instances.get(second.module());
    if (code2 == null) {
      throw new Refused("flushStdHandles module not instantiated");
    }
    return new Info[] {first, code2.info(Json.num(second.entry().get("label"), "label"))};
  }

  /**
   * R-7 (ADR 0018 §1) plus W17-1 export publication (ADR 0012 §1c):
   * cross-check every reachable function binding's {@link Info#formalArity}
   * against its manifest {@code arity}, then publish every reachable
   * exported {@code FUNCTION} binding's {@link Info} into {@link
   * ImportBootstrap} keyed by {@code (unit, module, symbol)}. The entry
   * check and the import check already compare manifest arities; this pass
   * guards the cross-module path against a skewed count by tying the defining
   * module's {@link Info} to the same manifest number (transitively covering
   * imports). Publication only ever adds entries for bindings this method
   * just validated, so per-callsite {@code invokedynamic ImportBootstrap}
   * linkage resolves exclusively through RTS-validated registrations.
   */
  private void checkFormalArity() throws Refused, Json.Refused {
    for (String k : reachable) {
      Binding b = bindings.get(k);
      if (b == null) {
        continue;
      }
      Map<String, Object> e = b.entry();
      if (!"function".equals(e.get("kind"))) {
        continue;
      }
      Code code = instances.get(b.module());
      if (code == null) {
        continue;
      }
      int label = Json.num(e.get("label"), "label");
      Info info;
      try {
        info = code.info(label);
      } catch (RuntimeException ex) {
        throw new Refused("binding " + pretty(e.get("id")) + " has no Info at label " + label);
      }
      if (info == null) {
        // VSF-3: no silent skip. Production codegen always materialises a
        // FUNCTION Info, and test stubs must do the same.
        throw new Refused("binding " + pretty(e.get("id")) + " has no Info at label " + label);
      }
      if (info.kind != Abi.FUNCTION) {
        throw new Refused("binding " + pretty(e.get("id")) + " is a manifest function but not a FUNCTION Info");
      }
      int manifestArity = Json.num(e.get("arity"), "arity");
      if (info.formalArity != manifestArity) {
        throw new Refused("binding " + pretty(e.get("id")) + " has formal arity " + info.formalArity
            + " but manifest arity " + manifestArity);
      }
    }
    publishImportDirects();
  }

  /**
   * W17-1 (ADR 0012 §1c): publish every reachable exported {@code FUNCTION}
   * binding's {@link Info} into {@link ImportBootstrap}. Only no-{@code ord}
   * bindings whose identity module matches their declaring manifest (the N1
   * rule) and whose owner instance materialized a {@code FUNCTION} info are
   * published; every other shape is skipped. Publication never fails a link:
   * the strict validation above already ran, so an anomaly here can only be
   * a publish-side skew, which the {@code invokedynamic} fallback covers by
   * relinking (or refusing fail-closed).
   */
  private void publishImportDirects() {
    for (String k : reachable) {
      Binding b = bindings.get(k);
      if (b == null) {
        continue;
      }
      Map<String, Object> e = b.entry();
      if (!"function".equals(e.get("kind"))) {
        continue;
      }
      Code code = instances.get(b.module());
      if (code == null) {
        continue;
      }
      Object idRaw = e.get("id");
      if (!(idRaw instanceof Map)) {
        continue;
      }
      @SuppressWarnings("unchecked")
      Map<String, Object> id = (Map<String, Object>) idRaw;
      if (id.containsKey("ord")) {
        continue;
      }
      Object unit = id.get("unit");
      Object mod = id.get("module");
      Object name = id.get("name");
      if (!(unit instanceof String u) || !(mod instanceof String m) || !(name instanceof String n)) {
        continue;
      }
      if (!b.module().equals(m)) {
        continue;
      }
      Object labelRaw = e.get("label");
      if (!(labelRaw instanceof Number)) {
        continue;
      }
      Info info;
      try {
        info = code.info(((Number) labelRaw).intValue());
      } catch (RuntimeException ex) {
        continue;
      }
      if (info == null || info.kind != Abi.FUNCTION) {
        continue;
      }
      ImportBootstrap.register(u, m, n, info);
    }
  }

  private void reach(String start) throws Refused, Json.Refused {
    Deque<String> work = new ArrayDeque<>();
    work.push(start);
    while (!work.isEmpty()) {
      String k = work.pop();
      if (!reachable.add(k)) {
        continue;
      }
      Binding b = bindings.get(k);
      if (b == null) {
        throw new Refused("missing identity " + prettyKey(k));
      }
      if ("refused".equals(b.entry().get("kind"))) {
        throw new Refused("reachable binding " + pretty(b.entry().get("id")) + " is refused: " + b.entry().get("refusal"));
      }
      for (Object r : Json.arr(b.entry().get("refs"), "refs")) {
        Map<String, Object> rm = Json.obj(r, "ref");
        String rk = key(rm);
        if ("constructor".equals(rm.get("entity"))) {
          if (!constructors.containsKey(rk)) {
            throw new Refused("missing constructor " + pretty(rm));
          }
          continue;
        }
        // Wave 35D: parse the referenced module's manifest on demand so
        // the walk only inflates manifests of reachable modules.
        if (rm.get("module") instanceof String refModule) {
          ensureManifestParsed(refModule);
        }
        work.push(rk);
      }
    }
  }

  /**
   * Check {@code module} and every module it needs; construct nothing.
   *
   * <p>Walks the import graph with an explicit stack so a long import chain
   * cannot overflow the host Java stack (RC-10). Strongly connected
   * components (ADR 0016) are discovered by iterative Tarjan DFS seeded
   * from the entry; every member of one SCC passes the per-module checks
   * before any member's plan is published, and SCCs complete in
   * topological order of the SCC DAG.
   */
  private void plan(String start) throws Refused, Loader.Rejected, Json.Refused {
    if (plans.containsKey(start)) {
      return;
    }
    planStarts(java.util.List.of(start));
  }

  /**
   * Tarjan plan over several entry modules with shared index/lowlink
   * state. Each unvisited start is pushed and its DFS is exhausted
   * before the next start begins (sequential per-root runs sharing
   * state): no unprocessed unrelated root ever sits on the SCC stack,
   * so a one-way cross-unit edge can never merge two units into a
   * false cycle. Single start behaves exactly like the former {@link
   * #plan}.
   */
  private void planStarts(java.util.List<String> starts) throws Refused, Loader.Rejected, Json.Refused {
    Map<String, Integer> index = new HashMap<>();
    Map<String, Integer> low = new HashMap<>();
    Map<String, Plan> checked = new HashMap<>();
    Deque<String> sccStack = new ArrayDeque<>();
    Set<String> onStack = new HashSet<>();
    int[] nextIndex = {0};
    Deque<ModuleFrame> stack = new ArrayDeque<>();
    for (String start : starts) {
      if (index.containsKey(start)) {
        continue;
      }
      stack.push(visit(start, checked, index, low, sccStack, onStack, nextIndex));
      while (!stack.isEmpty()) {
        ModuleFrame frame = stack.peek();
        if (frame.next < frame.successors.size()) {
          String dep = frame.successors.get(frame.next++);
          if (!index.containsKey(dep)) {
            stack.push(visit(dep, checked, index, low, sccStack, onStack, nextIndex));
          } else if (onStack.contains(dep)) {
            low.put(frame.module, Math.min(low.get(frame.module), index.get(dep)));
          }
        } else {
          stack.pop();
          if (low.get(frame.module).equals(index.get(frame.module))) {
            completeScc(frame.module, checked, sccStack, onStack);
          } else if (!stack.isEmpty()) {
            ModuleFrame parent = stack.peek();
            low.put(parent.module, Math.min(low.get(parent.module), low.get(frame.module)));
          }
        }
      }
    }
  }

  /**
   * Run every per-module check for {@code module} (the checks {@link #plan}
   * ran inline before SCC linking), assign its Tarjan number, and return
   * its frame. The checked plan stays unpublished until the SCC completes.
   */
  private ModuleFrame visit(String module, Map<String, Plan> checked, Map<String, Integer> index, Map<String, Integer> low,
      Deque<String> sccStack, Set<String> onStack, int[] nextIndex) throws Refused, Loader.Rejected, Json.Refused {
    // Wave 35D: defensive on-demand parse (the reachability walk normally
    // parsed this module already); absent stays the same refusal.
    if (!ensureManifestParsed(module)) {
      throw new Refused("no manifest for module " + module);
    }
    Map<String, Object> m = manifests.get(module);
    List<Object> imp = Json.arr(m.get("imports"), "imports");
    String[] importModules = new String[imp.size()];
    int[] importLabels = new int[imp.size()];
    for (int j = 0; j < importModules.length; j++) {
      Map<String, Object> im = Json.obj(imp.get(j), "import");
      String k = key(im.get("id"));
      if (!reachable.contains(k)) {
        continue;
      }
      Binding target = bindings.get(k);
      if (target == null || !"function".equals(target.entry().get("kind"))) {
        throw new Refused(module + " imports " + pretty(im.get("id")) + ", which is not a function");
      }
      // N3: missing import fields are Refused, not NPE.
      Object imArity = im.get("arity");
      Object imArgs = im.get("arg_reps");
      if (imArity == null || imArgs == null) {
        throw new Refused(module + " import " + pretty(im.get("id")) + " is missing arity or arg_reps");
      }
      if (!imArity.equals(target.entry().get("arity")) || !imArgs.equals(target.entry().get("arg_reps"))) {
        throw new Refused(module + " imports " + pretty(im.get("id")) + " with arity " + imArity + " and representations "
            + imArgs + ", but it has arity " + target.entry().get("arity") + " and representations " + target.entry().get("arg_reps"));
      }
      // C8: result reps must agree (tampered JARs from separate builds).
      Object imResult = im.get("result_reps");
      Object targetResult = target.entry().get("result_reps");
      if (!java.util.Objects.equals(imResult, targetResult)) {
        throw new Refused(module + " imports " + pretty(im.get("id")) + " with result representations "
            + imResult + ", but it returns " + targetResult);
      }
      importModules[j] = target.module();
      importLabels[j] = Json.num(target.entry().get("label"), "label");
    }
    List<Object> st = Json.arr(m.get("statics"), "statics");
    Object[] statics = new Object[st.size()];
    List<CafFill> cafFills = new ArrayList<>();
    List<OwnCaf> ownCafs = new ArrayList<>();
    List<ClosureFunctionFill> closureFunctions = new ArrayList<>();
    List<ClosureCafFill> closureCafs = new ArrayList<>();
    List<String> deferred = new ArrayList<>();
    Set<String> owners = new HashSet<>();
    for (int k = 0; k < statics.length; k++) {
      Map<String, Object> sm = Json.obj(st.get(k), "static");
      String sk = key(sm.get("id"));
      String kind = Json.str(sm.get("kind"), "kind");
      if (kind.equals("caf")) {
        cafSlot(module, k, sk, cafFills, ownCafs);
        statics[k] = null;
      } else if (kind.equals("addr")) {
        statics[k] = reachable.contains(sk) ? addrValue(sk) : null;
      } else if (kind.equals("constructor")) {
        statics[k] = nullaryValue(sk);
      } else if (kind.equals("closure")) {
        if (reachable.contains(sk)) {
          Binding target = bindings.get(sk);
          if (target == null) {
            throw new Refused("missing identity " + prettyKey(sk));
          }
          Map<String, Object> id = Json.obj(target.entry().get("id"), "id");
          if (!"binding".equals(id.get("entity")) || id.containsKey("ord")) {
            throw new Refused("closure slot " + prettyKey(sk) + " is not a unique external binding");
          }
          Object targetKind = target.entry().get("kind");
          if ("refused".equals(targetKind)) {
            throw new Refused("reachable binding " + pretty(target.entry().get("id")) + " is refused: "
                + target.entry().get("refusal"));
          }
          if ("function".equals(targetKind)) {
            int arity = Json.num(target.entry().get("arity"), "arity");
            if (arity < 1) {
              throw new Refused("closure slot " + prettyKey(sk) + " names a function with formal arity " + arity);
            }
            owners.add(target.module());
            closureFunctions.add(new ClosureFunctionFill(k, target.module(), sk,
                Json.num(target.entry().get("label"), "label")));
          } else if ("caf".equals(targetKind)) {
            owners.add(target.module());
            closureCafs.add(new ClosureCafFill(k, target.module(), sk,
                Json.num(target.entry().get("label"), "label")));
          } else if ("static".equals(targetKind)) {
            staticSlots.computeIfAbsent(sk, x -> new ArrayList<>()).add(new Slot(module, k));
            deferred.add(sk);
          } else {
            throw new Refused("closure slot " + prettyKey(sk) + " names a binding of unsupported kind " + targetKind);
          }
        }
        statics[k] = null;
      } else if (reachable.contains(sk)) {
        staticSlots.computeIfAbsent(sk, x -> new ArrayList<>()).add(new Slot(module, k));
        deferred.add(sk);
        statics[k] = null;
      } else {
        statics[k] = null;
      }
    }
    // Validate every deferred static now (XS-3): flavor, representation,
    // cycle and reachability checks all run in plan(), before any class
    // is instantiated. Values are built by fillCafs after all instances
    // exist. Slots are validated in manifest order, like the old builder.
    validateStatics(deferred, owners);
    List<String> staticOwners = new ArrayList<>(owners);
    staticOwners.sort(null);
    List<Object> cs = Json.arr(m.get("constructors"), "constructors");
    Info[] cons = new Info[cs.size()];
    for (int c = 0; c < cons.length; c++) {
      String conKey = key(Json.obj(cs.get(c), "constructor").get("id"));
      cons[c] = constructors.get(conKey);
      // Wave 22B: publish the settled descriptor the cons[] array path
      // delivers, keyed by the canonical constructor symbol Codegen emits in
      // LinkerCondyBootstrap condy sites. Link-published immutables only;
      // mutable CAFs never publish here (INV-RTS-003).
      LinkerCondyBootstrap.publishInfo(conKey, cons[c]);
      // S3: the published descriptor is link-current; feed IS/IP/IN on.
      BigNatOps.noteConstructorInfo(cons[c]);
    }
    String unit = Json.str(m.get("unit"), "unit");
    String className = Json.str(m.get("class"), "class");
    final String modulePrefix;
    try {
      modulePrefix = modulePrefix(unit, module);
    } catch (IllegalArgumentException e) {
      throw new Refused(module + ": " + e.getMessage());
    }
    if (!className.equals(modulePrefix) && !className.startsWith(modulePrefix + "$")) {
      throw new Refused(module + ": class " + className + " is outside unit/module namespace " + modulePrefix);
    }
    StartupTimings.Scope generatedVerifyPhase =
        StartupTimings.begin("generated_class_load_init");
    try {
      // W15-4: upfront confinement check runs in BOTH modes (ADR 0012 §1:
      // corrupt bytes are refused before ANY shard is defined). Lazy mode
      // defers only defineClass/defineHiddenClass, never this check.
      // Wave 35C: the lazy path fetches exactly this module's bytes (plus a
      // wired digest pre-check and an optional pre-verified parent hit).
      verifyClassBytes(module, className, modulePrefix);
    } finally {
      generatedVerifyPhase.close();
    }
    if (wired != null) {
      // Pre-resolved integer wiring cross-check: the image's recorded import
      // targets must agree with the manifest bindings resolution exactly.
      // Any divergence (stale or tampered image) refuses the link.
      checkWiredImports(module, importModules, importLabels);
    }
    checked.put(module,
        new Plan(className, modulePrefix, importModules, importLabels, statics, cons, List.copyOf(cafFills),
            List.copyOf(ownCafs), List.copyOf(closureFunctions), List.copyOf(closureCafs), List.copyOf(staticOwners)));
    ModuleFrame frame = new ModuleFrame(module);
    frame.importModules = importModules;
    frame.importLabels = importLabels;
    // SCC edges: CAF edges, then import edges, then static-owner edges,
    // each in manifest order — the visit order the pre-SCC walk produced.
    List<String> successors = new ArrayList<>(cafFills.size() + importModules.length + staticOwners.size());
    // A reachable foreign CAF needs its owner's instance, like an import.
    for (CafFill f : cafFills) {
      successors.add(f.module());
    }
    for (String dep : importModules) {
      if (dep != null) {
        successors.add(dep);
      }
    }
    // ADR 0016 S2 item 1: static-owner references are SCC edges.
    for (String owner : staticOwners) {
      if (!owner.equals(module)) {
        successors.add(owner);
      }
    }
    frame.successors = successors;
    index.put(module, nextIndex[0]);
    low.put(module, nextIndex[0]);
    nextIndex[0]++;
    sccStack.push(module);
    onStack.add(module);
    return frame;
  }

  /**
   * Pop one SCC off the Tarjan stack and publish its members' plans in
   * sorted member order, recording topological completion order for
   * {@link #instance}. An SCC spanning more than one unit refuses (SCC-D2):
   * package dependencies are acyclic, so a mixed cycle implies mismatched
   * or tampered artefacts.
   */
  private void completeScc(String root, Map<String, Plan> checked, Deque<String> sccStack, Set<String> onStack)
      throws Refused {
    List<String> members = new ArrayList<>();
    String m;
    do {
      m = sccStack.pop();
      onStack.remove(m);
      members.add(m);
    } while (!m.equals(root));
    members.sort(null);
    String unit = null;
    for (String member : members) {
      String u = String.valueOf(manifests.get(member).get("unit"));
      if (unit == null) {
        unit = u;
      } else if (!unit.equals(u)) {
        throw new Refused("cross-unit module cycle through " + members);
      }
    }
    int scc = sccOrder.size();
    for (String member : members) {
      sccOf.put(member, scc);
      plans.put(member, checked.remove(member));
    }
    sccOrder.add(members);
  }

  /**
   * Define and construct every planned module, SCC by SCC in topological
   * order, so every extra-SCC import resolves from an already-constructed
   * instance. Intra-SCC import slots stay blank until {@link #fillCafs}.
   * A plain loop over the recorded order (RC-10): no Java recursion.
   *
   * <p>W15-4: in lazy mode ({@link #lazyEager} non-null) modules outside
   * the eager set are skipped here and defined later by
   * {@link #materializeAuxiliary}; every skipped module was still verified
   * upfront in {@link #plan}, and any materialized module naming a skipped
   * one refuses via {@link #ownerInfo} (fail-closed, never silent).
   */
  private Code instance(String start) throws Refused, Loader.Rejected {
    StartupTimings.Scope generatedPhase =
        StartupTimings.begin("generated_class_load_init");
    try {
      for (List<String> scc : sccOrder) {
        for (String module : scc) {
          if (lazyEager != null && !lazyEager.contains(module)) {
            continue;
          }
          defineModule(module);
        }
      }
      Code code = instances.get(start);
      if (code == null && lazyEager != null) {
        throw new Refused("entry module " + start + " was deferred by lazy shards; "
            + "it must be in the eager entry closure");
      }
      // Wave 22B: link-burst completion. Any CAF seals queued while defining
      // and constructing this burst get one batched syncAll fence here
      // instead of one global fence per sealed site.
      CafBootstrap.flushPendingSeals();
      return code;
    } finally {
      generatedPhase.close();
    }
  }

  /**
   * Define and construct one planned module (W15-4 extraction of the
   * former {@link #instance} loop body, shared with
   * {@link #materializeAuxiliary}). Extra-SCC imports resolve from
   * already-constructed instances; a missing extra-SCC instance is a loud
   * {@link NullPointerException}-free refusal via the caller's
   * {@link #ownerInfo} contract — here it surfaces as a refused link
   * because the eager closure provably contains every such dependency.
   */
  private void defineModule(String module) throws Loader.Rejected {
    if (instances.containsKey(module)) {
      return;
    }
    Plan p = plans.get(module);
    int self = sccOf.get(module);
    Info[] imports = new Info[p.importModules().length];
    for (int j = 0; j < imports.length; j++) {
      String dep = p.importModules()[j];
      if (dep != null && sccOf.get(dep) != self) {
        Code depCode = instances.get(dep);
        if (depCode == null) {
          throw new Loader.Rejected(p.className() + ": import " + dep
              + " was never instantiated (lazy shard not materialized)");
        }
        imports[j] = depCode.info(p.importLabels()[j]);
      }
    }
    // Wave 35C: pre-verified boot fast path (shared-Leyden launches) or the
    // regular Loader define path. Either way companions resolve before
    // instantiation and definedShards records the materialized module.
    Class<?> cls = loadModuleClass(module, p);
    Code code;
    try {
      code = (Code) cls.getConstructor(Info[].class, Object[].class, Info[].class)
          .newInstance(imports, p.statics(), p.constructors());
    } catch (ReflectiveOperationException e) {
      throw new Loader.Rejected(p.className() + ": cannot be instantiated: " + e);
    }
    // THUNK/PAP seam (contract §5): trust-mark immediately after
    // construction, before any fiber can observe this instance.
    code.markTrusted();
    instances.put(module, code);
    importTables.put(module, imports);
    // Wave 22B: publish the module singleton for static-link companion
    // twins (Codegen's public static b<N>$direct delegates load it through
    // a LinkerCondyBootstrap constant). The symbol is derivable identically
    // at compile time; the instance is immutable post-construction (fixed
    // imports/constructors tables), so a cached constant stays valid, and a
    // later link simply republishes (last link wins, like every entry in
    // the shared condy tables).
    LinkerCondyBootstrap.publish(codeSingletonSymbol(p.className()), code);
  }

  /**
   * Wave 35C test seam: overrides the boot-parent loader for the
   * pre-verified fast path. Null (the default) means {@code
   * JarMain.class.getClassLoader()}. Tests set and reset it around one
   * link; production never sets it.
   */
  static ClassLoader bootParentForTests = null;

  /** Modules whose bytes resolved through the pre-verified parent (snapshot for checks). */
  public Set<String> bootVerifiedModules() {
    return new LinkedHashSet<>(bootVerified);
  }

  private final Set<String> bootVerified = new LinkedHashSet<>();
  private final Set<String> trustedSharedBoot = new HashSet<>();

  private static boolean matchesTrustedSharedBoot(String internalName, WiredImage.Row row) {
    Map<String, byte[]> bootShas = WiredImage.sharedBootDigests();
    if (bootShas.isEmpty()) {
      return false;
    }
    byte[] mainSha = bootShas.get(internalName);
    if (mainSha == null || !java.security.MessageDigest.isEqual(mainSha, row.classSha)) {
      return false;
    }
    for (int i = 0; i < row.companionSuffixes.size(); i++) {
      byte[] compSha = bootShas.get(internalName + row.companionSuffixes.get(i));
      if (compSha == null
          || !java.security.MessageDigest.isEqual(compSha, row.companionShas.get(i))) {
        return false;
      }
    }
    return true;
  }

  /** Whether this link carries a parsed wired image. */
  public boolean hasWiredImage() {
    return wired != null;
  }

  /**
   * Wave 35C upfront class check shared by both paths. The eager path keeps
   * the exact {@link Loader#verify} behavior; the lazy path fetches exactly
   * this module's bytes (wired digest pre-check first), runs the same static
   * {@link Loader#check}, and records the module — or resolves it through
   * the pre-verified parent without inflating program bytes at all.
   */
  private void verifyClassBytes(String module, String internalName, String modulePrefix)
      throws Loader.Rejected, Refused {
    if (lazyJar == null) {
      if (wired != null) {
        verifyWiredRow(module, classBytesOf(module, internalName), linkJsonByModule.get(module));
      }
      loader.verify(internalName, modulePrefix);
      verifiedShards.add(module);
      return;
    }
    byte[] linkJson = linkJsonByModule.get(module);
    if (wired != null) {
      WiredImage.Row row = wired.row(module);
      if (row == null) {
        throw new Refused("wired-image: module " + module + " is not in the wired image");
      }
      if (!row.className.equals(internalName)) {
        throw new Loader.Rejected(
            "wired-image: class mismatch for module " + module + ": image has " + row.className);
      }
      if (linkJson == null
          || !java.security.MessageDigest.isEqual(WiredImage.sha256(linkJson), row.linkJsonSha)) {
        throw new Loader.Rejected("wired-image: manifest digest mismatch for module " + module);
      }
      // Wave 35D shared-Leyden fast path: when JarMain's own shared JAR carries
      // pre-verified boot digests (trained + statically checked via Main --train-boot)
      // and both the main class and all companions match this wired row's SHA-256,
      // resolve straight from AppClassLoader's Leyden AOTCache with zero bytecode
      // inflation and zero Loader.check re-parsing.
      if (bootParentForTests == null && matchesTrustedSharedBoot(internalName, row)) {
        verifiedShards.add(module);
        bootVerified.add(module);
        trustedSharedBoot.add(module);
        return;
      }
      // Pre-verified parent hit: the program jar need not even carry these
      // bytes (shared-cache launches keep boot classes in the shared JAR).
      // Parent bytes must match the receipt AND pass the static check.
      if (!lazyJar.contains(internalName + ".class") && !classBytesByInternal.containsKey(internalName)) {
        byte[] parentBytes = parentClassBytes(internalName);
        if (parentBytes == null) {
          throw new Loader.Rejected("no class " + internalName);
        }
        if (!java.security.MessageDigest.isEqual(WiredImage.sha256(parentBytes), row.classSha)) {
          throw new Loader.Rejected(
              "wired-image: shared boot class mismatch for module " + module);
        }
        Loader.check(internalName, modulePrefix, parentBytes);
        verifiedShards.add(module);
        bootVerified.add(module);
        return;
      }
    }
    byte[] bytes = fetchClassBytes(internalName);
    if (wired != null) {
      verifyWiredRow(module, bytes, linkJson);
    }
    Loader.check(internalName, modulePrefix, bytes);
    verifiedShards.add(module);
  }

  /** Digest pre-check of one module's exact bytes against its wired row (before {@link Loader#check}). */
  private void verifyWiredRow(String module, byte[] classBytes, byte[] linkJson)
      throws Loader.Rejected {
    WiredImage.Row row = wired.row(module);
    if (row == null) {
      throw new Loader.Rejected("wired-image: module " + module + " is not in the wired image");
    }
    if (classBytes == null
        || !java.security.MessageDigest.isEqual(WiredImage.sha256(classBytes), row.classSha)) {
      throw new Loader.Rejected("wired-image: class digest mismatch for module " + module);
    }
    if (linkJson == null
        || !java.security.MessageDigest.isEqual(WiredImage.sha256(linkJson), row.linkJsonSha)) {
      throw new Loader.Rejected("wired-image: manifest digest mismatch for module " + module);
    }
  }

  /** Cross-check the manifest-resolved imports against the wired integer wiring. */
  private void checkWiredImports(String module, String[] importModules, int[] importLabels)
      throws Loader.Rejected {
    WiredImage.Row row = wired.row(module);
    if (row == null) {
      throw new Loader.Rejected("wired-image: module " + module + " is not in the wired image");
    }
    if (row.importTargets.length != importModules.length
        || row.importLabels.length != importLabels.length) {
      throw new Loader.Rejected("wired-image: import wiring length mismatch for module " + module);
    }
    for (int j = 0; j < importModules.length; j++) {
      int expected;
      if (importModules[j] == null) {
        expected = -1;
      } else {
        expected = wired.indexOf(importModules[j]);
        if (expected < 0) {
          throw new Loader.Rejected(
              "wired-image: import " + importModules[j] + " of " + module + " not in image table");
        }
      }
      if (row.importTargets[j] != expected || row.importLabels[j] != importLabels[j]) {
        throw new Loader.Rejected("wired-image: import wiring mismatch for module " + module);
      }
    }
  }

  /** Exact class bytes previously observed (eager map or lazy fetch cache). */
  private byte[] classBytesOf(String module, String internalName) {
    byte[] hit = classBytesByInternal.get(internalName);
    if (hit != null) {
      return hit;
    }
    return lazyClassBytes.get(internalName);
  }

  /** Fetch (and cache) one module class from the lazy jar view. */
  private byte[] fetchClassBytes(String internalName) throws Loader.Rejected {
    byte[] hit = lazyClassBytes.get(internalName);
    if (hit != null) {
      return hit;
    }
    byte[] bytes;
    try {
      bytes = lazyJar.fetch(internalName + ".class");
    } catch (java.io.IOException e) {
      throw new Loader.Rejected("no class " + internalName + ": " + e.getMessage());
    }
    lazyClassBytes.put(internalName, bytes);
    classBytesByInternal.put(internalName, bytes);
    return bytes;
  }

  /** Parent-loader bytes for {@code internalName}, or null when absent/unreadable. */
  private byte[] parentClassBytes(String internalName) {
    ClassLoader parent = bootParentForTests != null ? bootParentForTests : JarMain.class.getClassLoader();
    try (java.io.InputStream in = parent.getResourceAsStream(internalName + ".class")) {
      if (in == null) {
        return null;
      }
      return in.readAllBytes();
    } catch (java.io.IOException | RuntimeException e) {
      return null;
    }
  }

  /**
   * Materialize the single shared {@link Loader} from exactly the reachable
   * set: every planned module's fetched bytes plus the planned prefixes'
   * companions (the same universe the eager reader inflates). No-op on the
   * eager path and after the first call.
   */
  private void requireLoader() throws Loader.Rejected {
    if (loader != null) {
      return;
    }
    Map<String, byte[]> classes = new HashMap<>(lazyClassBytes);
    Set<String> prefixes = new HashSet<>();
    for (Map.Entry<String, Plan> e : plans.entrySet()) {
      if (!bootVerified.contains(e.getKey())) {
        prefixes.add(e.getValue().modulePrefix());
      }
    }
    for (String name : lazyJar.entryNames()) {
      if (!name.endsWith(".class") || isSkippedLinkerEntry(name)) {
        continue;
      }
      String internal = name.substring(0, name.length() - ".class".length());
      if (classes.containsKey(internal)) {
        continue;
      }
      boolean companion = false;
      for (String prefix : prefixes) {
        if (internal.startsWith(prefix + "$")) {
          companion = true;
          break;
        }
      }
      if (!companion) {
        continue;
      }
      byte[] bytes;
      try {
        bytes = lazyJar.fetch(name);
      } catch (java.io.IOException e) {
        throw new Loader.Rejected("no class " + internal + ": " + e.getMessage());
      }
      classes.put(internal, bytes);
      classBytesByInternal.put(internal, bytes);
    }
    this.loader = new Loader(classes);
  }

  /**
   * Define one planned module: the pre-verified boot fast path when the
   * module resolved through the shared parent during {@link
   * #verifyClassBytes} (zero {@code defineClass}, zero program-byte
   * inflation for it), else the regular {@link Loader} define path with
   * companions. Instantiation and singleton publication are identical, so
   * per-link {@link Code} instance isolation is unchanged.
   */
  private Class<?> loadModuleClass(String module, Plan p) throws Loader.Rejected {
    if (wired != null && bootVerified.contains(module)) {
      Class<?> boot = bootClassIfLoaded(module, p);
      if (boot != null) {
        definedShards.add(module);
        return boot;
      }
      // The parent changed between plan and define: fall back to program
      // bytes (still digest-checked), never to an unchecked class.
      if (!lazyClassBytes.containsKey(p.className())
          && !classBytesByInternal.containsKey(p.className())) {
        fetchClassBytes(p.className());
      }
    }
    requireLoader();
    Class<?> cls = loader.load(p.className(), p.modulePrefix());
    // ISO-05 Part 2: define wide-Con companions before instantiation, so the
    // module's closures can link against them (they are part of the eager
    // closure, with no <clinit> and therefore no observable side effect).
    loader.loadCompanions(p.modulePrefix());
    definedShards.add(module);
    return cls;
  }

  /**
   * Resolve a boot-verified module through the shared parent loader: the
   * main class plus every wired companion must already be defined there
   * with receipt-matching, statically-checked bytes. Any miss, skew, or
   * linkage failure returns null (the caller falls back to the {@link
   * Loader} path); a receipt mismatch on present bytes refuses loudly.
   */
  private Class<?> bootClassIfLoaded(String module, Plan p) throws Loader.Rejected {
    WiredImage.Row row = wired.row(module);
    if (row == null || !row.className.equals(p.className())) {
      return null;
    }
    ClassLoader parent = bootParentForTests != null ? bootParentForTests : JarMain.class.getClassLoader();
    String binary = p.className().replace('/', '.');
    Class<?> main;
    try {
      main = Class.forName(binary, false, parent);
    } catch (ClassNotFoundException | LinkageError e) {
      return null;
    }
    if (bootParentForTests == null && trustedSharedBoot.contains(module)) {
      if (!WiredImage.sameCodeSource(main, JarMain.class)) {
        return null;
      }
      for (int i = 0; i < row.companionSuffixes.size(); i++) {
        String internal = p.className() + row.companionSuffixes.get(i);
        Class<?> comp;
        try {
          comp = Class.forName(internal.replace('/', '.'), false, parent);
        } catch (ClassNotFoundException | LinkageError e) {
          return null;
        }
        if (!WiredImage.sameCodeSource(comp, JarMain.class)) {
          return null;
        }
      }
      return main;
    }
    byte[] parentBytes = parentClassBytes(p.className());
    if (parentBytes == null
        || !java.security.MessageDigest.isEqual(WiredImage.sha256(parentBytes), row.classSha)) {
      throw new Loader.Rejected("wired-image: shared boot class mismatch for module " + module);
    }
    for (int i = 0; i < row.companionSuffixes.size(); i++) {
      String suffix = row.companionSuffixes.get(i);
      String internal = p.className() + suffix;
      byte[] companionBytes = parentClassBytes(internal);
      if (companionBytes == null) {
        return null;
      }
      if (!java.security.MessageDigest.isEqual(WiredImage.sha256(companionBytes),
          row.companionShas.get(i))) {
        throw new Loader.Rejected("wired-image: shared boot companion mismatch for " + internal);
      }
      try {
        Loader.check(internal, p.modulePrefix(), companionBytes);
      } catch (Loader.Rejected e) {
        throw new Loader.Rejected("wired-image: shared boot companion rejected for " + internal
            + ": " + e.getMessage());
      }
      try {
        Class.forName(internal.replace('/', '.'), false, parent);
      } catch (ClassNotFoundException | LinkageError e) {
        return null;
      }
    }
    return main;
  }

  /**
   * Emit the wired image for the just-completed link from this linker's own
   * verified state: sorted module table, exact-byte digests, and
   * pre-resolved integer import wiring. Packaging stores the result at
   * {@code META-INF/ghcjvm/wired-image.bin} (STORED, deterministic); the
   * next cold start verifies against it before any {@code defineClass}.
   */
  public byte[] emitWiredImage() throws Refused {
    if (plans.isEmpty()) {
      throw new Refused("wired-image: nothing planned");
    }
    List<String> table = new ArrayList<>(plans.keySet());
    table.sort(null);
    Map<String, Integer> index = new HashMap<>();
    for (int i = 0; i < table.size(); i++) {
      index.put(table.get(i), i);
    }
    List<WiredImage.Row> rows = new ArrayList<>(table.size());
    for (String module : table) {
      Plan plan = plans.get(module);
      byte[] classBytes = classBytesByInternal.get(plan.className());
      byte[] linkJson = linkJsonByModule.get(module);
      if (classBytes == null || linkJson == null) {
        throw new Refused("wired-image: missing bytes for module " + module);
      }
      int[] targets = new int[plan.importModules().length];
      for (int j = 0; j < targets.length; j++) {
        String dep = plan.importModules()[j];
        if (dep == null) {
          targets[j] = -1;
        } else {
          Integer at = index.get(dep);
          if (at == null) {
            throw new Refused("wired-image: import " + dep + " of " + module + " not planned");
          }
          targets[j] = at;
        }
      }
      List<String> suffixes = new ArrayList<>();
      List<byte[]> shas = new ArrayList<>();
      for (Map.Entry<String, byte[]> e : classBytesByInternal.entrySet()) {
        if (e.getKey().startsWith(plan.modulePrefix() + "$")) {
          suffixes.add(e.getKey().substring(plan.modulePrefix().length()));
          shas.add(WiredImage.sha256(e.getValue()));
        }
      }
      rows.add(new WiredImage.Row(module, plan.className(), WiredImage.sha256(classBytes),
          WiredImage.sha256(linkJson), targets, plan.importLabels().clone(), suffixes, shas));
    }
    try {
      return WiredImage.render(rows);
    } catch (java.io.IOException e) {
      throw new Refused("wired-image: cannot render: " + e.getMessage());
    }
  }

  /**
   * Refresh the eager module set after planning (W15-4). Eager mode (flag
   * off) clears the scope so {@link #instance} and {@link #fillCafs} behave
   * exactly as before. Lazy mode computes the union of the successor
   * closures of the required seeds (the entry plus any explicitly returned
   * secondary root): precisely the modules whose Infos or values a
   * materialized module may need. Modules outside the closure (packaged
   * auxiliary roots and their exclusive dependencies) stay verified but
   * undefined until {@link #materializeAuxiliary}.
   */
  private void beginLazyScope(List<String> seeds) {
    if (!isLazyShards()) {
      lazyEager = null;
      return;
    }
    Set<String> eager = new HashSet<>();
    Deque<String> work = new ArrayDeque<>(seeds);
    while (!work.isEmpty()) {
      String m = work.pop();
      if (!eager.add(m)) {
        continue;
      }
      Plan p = plans.get(m);
      if (p == null) {
        continue;
      }
      for (String dep : p.importModules()) {
        if (dep != null) {
          work.push(dep);
        }
      }
      for (CafFill f : p.cafFills()) {
        work.push(f.module());
      }
      for (ClosureFunctionFill f : p.closureFunctions()) {
        work.push(f.owner());
      }
      for (ClosureCafFill c : p.closureCafs()) {
        work.push(c.owner());
      }
      for (String owner : p.staticOwners()) {
        work.push(owner);
      }
    }
    eager.retainAll(plans.keySet());
    lazyEager = eager;
  }

  /**
   * Define, fill, and register every deferred (cold) shard left over from a
   * lazy {@link #link} family call, in SCC order, then run the deferred
   * formal-arity cross-check over the newly materialized modules.
   *
   * <p>The deferred set is {@code planned - instantiated}; it is empty (and
   * this returns 0) when lazy mode is off or when every planned module was
   * already eager. The deferred wave runs inside its own {@link CafRegistry}
   * link stage, reuses the same {@link #fillCafs} (which skips already
   * materialized modules and already built statics), and registers the
   * {@link #pendingAuxExtras stashed auxiliary roots}. Idempotent: a second
   * call with nothing deferred returns 0.
   *
   * @return the number of newly defined module classes
   */
  public synchronized int materializeAuxiliary() throws Refused, Loader.Rejected, Json.Refused {
    // W15-FIX2 P1: a latched earlier failure rethrows instead of returning 0.
    if (auxMaterializeFailure != null) {
      rethrowLatchedAuxFailure();
    }
    // No-op fast path: nothing deferred and no stashed auxiliaries (this
    // covers eager links and lazy links whose entry closure was everything).
    Set<String> deferred = deferredShards();
    List<Binding> pending = new ArrayList<>(pendingAuxExtras);
    if (deferred.isEmpty() && pending.isEmpty()) {
      return 0;
    }
    int before = definedShards.size();
    // W15-FIX2 P1: stage auxiliary exports locally; publish to MallocOps only
    // after formal-arity validation and CAF commit have succeeded, so a failed
    // batch publishes zero exports and keeps its pending roots.
    Map<String, Object> stagedExports = new java.util.LinkedHashMap<>();
    CafRegistry.beginLinkStage();
    try {
      StartupTimings.Scope generatedPhase =
          StartupTimings.begin("generated_class_load_init");
      try {
        for (List<String> scc : sccOrder) {
          for (String module : scc) {
            if (!deferred.contains(module)) {
              continue;
            }
            defineModule(module);
          }
        }
      } finally {
        generatedPhase.close();
      }
      fillCafs();
      for (Binding b : pending) {
        stageOneExtra(b, stagedExports);
      }
      checkFormalArity();
      CafRegistry.commitLinkStage();
    } catch (Throwable t) {
      CafRegistry.abortLinkStageIfActive();
      if (auxMaterializeFailure == null) {
        auxMaterializeFailure = t;
      }
      if (t instanceof Refused r) {
        throw r;
      }
      if (t instanceof Loader.Rejected r) {
        throw r;
      }
      if (t instanceof Json.Refused r) {
        throw r;
      }
      if (t instanceof RuntimeException r) {
        throw r;
      }
      if (t instanceof Error e) {
        throw e;
      }
      throw new IllegalStateException("REFUSED: deferred shard materialization failed", t);
    }
    try {
      for (Map.Entry<String, Object> e : stagedExports.entrySet()) {
        MallocOps.registerForeignExport(e.getKey(), e.getValue());
      }
    } catch (RuntimeException | Error e) {
      if (auxMaterializeFailure == null) {
        auxMaterializeFailure = e;
      }
      try {
        MallocOps.removeForeignExports(stagedExports.keySet());
      } catch (Throwable ignored) {
      }
      throw e;
    }
    pendingAuxExtras.removeAll(pending);
    // Wave 22B: lazy-burst completion gets the same single batched seal
    // fence as the eager burst in instance().
    CafBootstrap.flushPendingSeals();
    int done = definedShards.size() - before;
    // P2: refresh the demand hook: disarm when nothing remains deferred,
    // otherwise keep it armed for further misses.
    try {
      armDemandHookIfDeferred();
    } catch (Throwable ignored) {
    }
    return done;
  }

  /**
   * W15-FIX2 P2: demand-materialize only the deferred cold shards that declare
   * {@code foreignExports} (plus their plan closure), leaving pure-Haskell
   * cold shards deferred. The demand hook (Java {@code invokeForeign} misses
   * and native {@code __ghcjvm_export_*} stub binding) calls this instead of
   * the full {@link #materializeAuxiliary}, so a C callback into a cold export
   * resolves without materializing unrelated pure shards. Atomic like the
   * full wave: staged exports publish only after validation and CAF commit;
   * failures latch and rethrow.
   *
   * @return the number of newly defined module classes
   */
  public synchronized int materializeDeferredForeignExports()
      throws Refused, Loader.Rejected, Json.Refused {
    if (auxMaterializeFailure != null) {
      rethrowLatchedAuxFailure();
    }
    Set<String> deferred = deferredShards();
    if (deferred.isEmpty() && pendingAuxExtras.isEmpty()) {
      return 0;
    }
    Set<String> exportOwners = new HashSet<>();
    for (Binding b : pendingAuxExtras) {
      if (deferred.contains(b.module()) && isForeignExportExtra(b)) {
        exportOwners.add(b.module());
      }
    }
    if (!deferred.isEmpty()) {
      for (Binding b : bindings.values()) {
        if (deferred.contains(b.module()) && isForeignExportExtra(b)) {
          exportOwners.add(b.module());
        }
      }
    }
    if (exportOwners.isEmpty()) {
      return 0;
    }
    Set<String> selective = planClosure(exportOwners);
    selective.retainAll(deferred);
    if (selective.isEmpty()) {
      return 0;
    }
    List<Binding> pending = new ArrayList<>();
    for (Binding b : pendingAuxExtras) {
      if (selective.contains(b.module())) {
        pending.add(b);
      }
    }
    int before = definedShards.size();
    Map<String, Object> stagedExports = new java.util.LinkedHashMap<>();
    CafRegistry.beginLinkStage();
    try {
      StartupTimings.Scope generatedPhase =
          StartupTimings.begin("generated_class_load_init");
      try {
        for (List<String> scc : sccOrder) {
          for (String module : scc) {
            if (!selective.contains(module)) {
              continue;
            }
            defineModule(module);
          }
        }
      } finally {
        generatedPhase.close();
      }
      fillCafs();
      for (Binding b : pending) {
        stageOneExtra(b, stagedExports);
      }
      checkFormalArity();
      CafRegistry.commitLinkStage();
    } catch (Throwable t) {
      CafRegistry.abortLinkStageIfActive();
      if (auxMaterializeFailure == null) {
        auxMaterializeFailure = t;
      }
      if (t instanceof Refused r) {
        throw r;
      }
      if (t instanceof Loader.Rejected r) {
        throw r;
      }
      if (t instanceof Json.Refused r) {
        throw r;
      }
      if (t instanceof RuntimeException r) {
        throw r;
      }
      if (t instanceof Error e) {
        throw e;
      }
      throw new IllegalStateException("REFUSED: deferred shard materialization failed", t);
    }
    try {
      for (Map.Entry<String, Object> e : stagedExports.entrySet()) {
        MallocOps.registerForeignExport(e.getKey(), e.getValue());
      }
    } catch (RuntimeException | Error e) {
      if (auxMaterializeFailure == null) {
        auxMaterializeFailure = e;
      }
      try {
        MallocOps.removeForeignExports(stagedExports.keySet());
      } catch (Throwable ignored) {
      }
      throw e;
    }
    pendingAuxExtras.removeAll(pending);
    // Wave 22B: lazy-burst completion gets the same single batched seal
    // fence as the eager burst in instance().
    CafBootstrap.flushPendingSeals();
    int done = definedShards.size() - before;
    try {
      armDemandHookIfDeferred();
    } catch (Throwable ignored) {
    }
    return done;
  }

  /** Plan-closure of {@code seeds} over the same successor edges {@link #plan} uses. */
  private Set<String> planClosure(Set<String> seeds) {
    Set<String> out = new HashSet<>();
    Deque<String> work = new ArrayDeque<>(seeds);
    while (!work.isEmpty()) {
      String m = work.pop();
      if (!out.add(m)) {
        continue;
      }
      Plan p = plans.get(m);
      if (p == null) {
        continue;
      }
      for (String dep : p.importModules()) {
        if (dep != null) {
          work.push(dep);
        }
      }
      for (CafFill f : p.cafFills()) {
        work.push(f.module());
      }
      for (ClosureFunctionFill f : p.closureFunctions()) {
        work.push(f.owner());
      }
      for (ClosureCafFill c : p.closureCafs()) {
        work.push(c.owner());
      }
      for (String owner : p.staticOwners()) {
        work.push(owner);
      }
    }
    out.retainAll(plans.keySet());
    return out;
  }

  /**
   * Fill every intra-SCC import slot and every deferred slot in one pass, after all instances exist (XS-OD-1;
   * ADR 0016 E1.4: no second pass). Modules are visited in sorted order so the fill order is deterministic. An
   * import slot resolves from the sibling instance's {@code info(label)}; a CAF slot resolves to the defining
   * module's registry cell, shared by identity with the owner's own slot: the same defining key the owner's
   * constructor registers (INV-RTS-003). An own-CAF slot is rewritten with that same resident and asserted
   * identical (XR-7: one logical writer). Static constructors build in dependency-first order and fill every
   * slot naming them, owner and importers alike. This runs on the linking thread inside {@link #link}, before
   * any {@code Fiber} exists. All static-defect checks ran in {@link #plan}; the only refusals left are the
   * typed residuals where the manifest disagrees with the code its labels point at.
   */
  private void fillCafs() throws Refused, Json.Refused {
    List<String> modules = new ArrayList<>(plans.keySet());
    modules.sort(null);
    for (String module : modules) {
      // W15-4: lazy waves fill only materialized modules; deferred modules
      // keep their planned statics arrays until materializeAuxiliary fills
      // them (eager mode: every planned module is materialized, no skip).
      if (lazyEager != null && !instances.containsKey(module)) {
        continue;
      }
      Plan p = plans.get(module);
      int self = sccOf.get(module);
      Info[] imports = importTables.get(module);
      for (int j = 0; j < p.importModules().length; j++) {
        String dep = p.importModules()[j];
        if (dep != null && sccOf.get(dep) == self) {
          imports[j] = instances.get(dep).info(p.importLabels()[j]);
        }
      }
      for (CafFill f : p.cafFills()) {
        p.statics()[f.index()] = cafCell("static ", f.key(), f.module(), f.key(), f.label());
      }
      for (OwnCaf o : p.ownCafs()) {
        Object resident = cafCell("own CAF slot ", o.key(), module, o.key(), o.label());
        Object current = p.statics()[o.index()];
        if (current != resident) {
          throw new Refused("own CAF slot " + prettyKey(o.key()) + " holds a second cell, not the registry resident");
        }
        p.statics()[o.index()] = resident;
      }
      for (ClosureFunctionFill f : p.closureFunctions()) {
        Object value = staticValues.get(f.key());
        if (value == null) {
          value = closureFunctionValue(f.owner(), f.key(), f.label());
          staticValues.put(f.key(), value);
        }
        p.statics()[f.index()] = value;
      }
      for (ClosureCafFill c : p.closureCafs()) {
        // OPT-14: parse the key text once (memoized); reuse for the
        // happy-path comparison and every refusal below.
        String ck = prettyCached(c.key());
        Info info = ownerInfo("closure slot " + ck, c.owner(), c.key(), c.label());
        if (!ck.equals(info.name)) {
          throw new Refused("closure slot " + ck + " label resolves to " + info.name);
        }
        if (info.kind != Abi.THUNK) {
          throw new Refused("closure slot " + ck + " labels a " + infoKindName(info.kind) + " info, not a THUNK");
        }
        // OPT-14: reuse the resident cell when the CAF key is already
        // registered instead of allocating a fresh thunk per slot.
        String rk = cafKey(c.owner(), c.key());
        Object resident = CafRegistry.lookup(rk);
        if (resident == null) {
          resident = CafRegistry.RUNTIME.putIfAbsent(rk, Thunk.cafThunk(info));
        }
        if (c.owner().equals(module)) {
          Object current = p.statics()[c.index()];
          if (current != resident) {
            throw new Refused("own closure CAF slot " + prettyKey(c.key()) + " holds a second cell, not the registry resident");
          }
        }
        p.statics()[c.index()] = resident;
      }
    }
    // P2: snapshot keys built before this wave so incremental
    // materialization skips already-built statics while preserving the
    // duplicate-build guard within the same wave.
    Set<String> alreadyBuilt = Set.copyOf(builtStatics);
    for (List<String> group : buildOrder) {
      // W15-4: build only groups owned by materialized modules (a hot group
      // can never name a deferred static: that edge would pull the owner
      // into the eager closure; eager mode: all groups build as before).
      if (lazyEager != null) {
        Binding home = bindings.get(group.get(0));
        if (home == null || !instances.containsKey(home.module())) {
          continue;
        }
      }
      boolean allDone = true;
      for (String k : group) {
        if (!alreadyBuilt.contains(k)) {
          allDone = false;
          break;
        }
      }
      if (allDone) {
        continue;
      }
      if (group.size() == 1 && !isSelfLoop(group.get(0))) {
        buildStatic(group.get(0), null);
        continue;
      }
      // An admitted intra-module cycle: one holder per member, members built
      // whole in sorted order with holders in not-yet-built fields, each
      // holder published exactly once to its member's Con (XS-OD-2).
      Map<String, Thunk> holders = new HashMap<>();
      for (String m : group) {
        holders.put(m, Thunk.linkHolder());
      }
      for (String m : group) {
        buildStatic(m, holders);
      }
      for (String m : group) {
        Thunk holder = holders.get(m);
        holder.publish(staticValues.get(m));
        if (holder.stateAcquire() != Thunk.INDIRECTION || !(holder.payload() instanceof Con)) {
          throw new Refused("link holder for " + prettyKey(m) + " was not published to a constructor");
        }
      }
    }
  }

  /** True when the validated static names itself as a static-constructor argument. */
  private boolean isSelfLoop(String key) {
    return staticPlans.get(key).args().stream().anyMatch(a -> a.flavor == StaticArg.STATIC && a.key.equals(key));
  }

  /**
   * Build one validated static constructor whole and fill every slot naming it. A static argument resolves to its
   * built value, or — inside an admitted cycle — to the target's holder when the target is not yet built (XR-3: in
   * sorted member order, exactly the fields naming not-yet-built same-group members hold holders).
   */
  private void buildStatic(String key, Map<String, Thunk> holders) throws Refused, Json.Refused {
    if (!builtStatics.add(key)) {
      throw new Refused("static " + prettyKey(key) + " built twice");
    }
    StaticPlan n = staticPlans.get(key);
    List<Long> words = new ArrayList<>();
    List<Object> refs = new ArrayList<>();
    for (StaticArg a : n.args()) {
      switch (a.flavor) {
        case StaticArg.WORD -> words.add(a.word);
        case StaticArg.NULLARY -> refs.add(nullaryValue(a.key));
        case StaticArg.ADDR -> refs.add(addrValue(a.key));
        case StaticArg.FUNC -> refs.add(functionValue(key, a.owner, a.key, a.label));
        case StaticArg.CAF -> refs.add(cafCell("static ", key, a.owner, a.key, a.label));
        case StaticArg.STATIC -> {
          Object v = staticValues.get(a.key);
          if (v == null && holders != null) {
            v = holders.get(a.key);
          }
          if (v == null) {
            throw new Refused("static " + prettyKey(key) + " refers to unbuilt static " + prettyKey(a.key));
          }
          refs.add(v);
        }
        case StaticArg.LABEL -> refs.add(labelValue(key, a.key, a.what));
        case StaticArg.NULL_ADDR -> refs.add(Addr.nullAddr());
        default -> throw new Refused("static " + prettyKey(key) + " has an unknown argument flavor");
      }
    }
    // Canonical empties: a word-free static shares Con.EMPTY_WORDS and a
    // reference-free static shares Con.EMPTY_REFS instead of minting a
    // fresh zero-length array per static (perf/specialized-con).
    long[] w = words.isEmpty() ? Con.EMPTY_WORDS : new long[words.size()];
    for (int i = 0; i < w.length; i++) {
      w[i] = words.get(i);
    }
    Object[] r = refs.isEmpty() ? Con.EMPTY_REFS : refs.toArray();
    // NULLARY-STATIC-REUSE (Goal 0024): a fieldless static aliases the
    // canonical constructor slot instead of minting a second carrier.
    // Shape-identical to the Con.make below (empty words/refs); only the
    // identity is unified, which reallyUnsafePtrEquality# observes.
    Con value = n.args().isEmpty() ? nullaryValue(n.conKey()) : Con.make(n.info(), w, r);
    if (Con.isSharedStaticBox(value)) {
      // A single-word INTLIKE/CHARLIKE static aliases the shared box
      // table through Con.make: mark a fresh carrier instead so the
      // shared entry stays pristine (never static, never owned).
      value = new Con.W1(value.info, ((Con.W1) value).w0);
    }
    value.markGuestStatic();
    staticValues.put(key, value);
    List<Slot> slots = staticSlots.get(key);
    if (slots != null) {
      for (Slot s : slots) {
        plans.get(s.module()).statics()[s.index()] = value;
      }
    }
  }

  /** The CAF registry key: the defining module plus the static key, exactly the bytes the constructor emits. */
  static String cafKey(String module, String key) {
    return module + "." + key;
  }

  /**
   * The registry cell for a CAF: the resident under the defining key, registering a fresh thunk only when absent.
   * The label must point at a THUNK info in the owner's code; anything else is the typed residual refusal.
   */
  private Object cafCell(String context, String ownerModule, String key, int label) throws Refused {
    Info info = ownerInfo(context, ownerModule, key, label);
    if (info.kind != Abi.THUNK) {
      throw new Refused(context + " names CAF " + prettyCached(key) + ", which labels a " + infoKindName(info.kind)
          + " info, not a THUNK");
    }
    // OPT-14: reuse the resident cell when present so repeated slots for
    // the same CAF key never allocate a distinct thunk per fill.
    String rk = cafKey(ownerModule, key);
    Object resident = CafRegistry.lookup(rk);
    if (resident != null) {
      return resident;
    }
    return CafRegistry.RUNTIME.putIfAbsent(rk, Thunk.cafThunk(info));
  }

  private Object cafCell(String contextPrefix, String contextKey, String ownerModule, String key, int label)
      throws Refused {
    Info info = ownerInfo(contextPrefix, contextKey, ownerModule, key, label);
    if (info.kind != Abi.THUNK) {
      throw new Refused(contextPrefix + prettyCached(contextKey) + " names CAF " + prettyCached(key)
          + ", which labels a " + infoKindName(info.kind) + " info, not a THUNK");
    }
    // OPT-14: reuse the resident cell when present so repeated slots for
    // the same CAF key never allocate a distinct thunk per fill.
    String rk = cafKey(ownerModule, key);
    Object resident = CafRegistry.lookup(rk);
    if (resident != null) {
      return resident;
    }
    return CafRegistry.RUNTIME.putIfAbsent(rk, Thunk.cafThunk(info));
  }

  /** A function value for a static-constructor field: the owner's info wrapped as a PAP (XS-2). */
  private Object functionValue(String context, String ownerModule, String key, int label) throws Refused {
    Info info = ownerInfo("static ", context, ownerModule, key, label);
    if (info.kind != Abi.FUNCTION) {
      throw new Refused("static " + prettyKey(context) + " names " + prettyKey(key) + " as a function, but it labels a "
          + infoKindName(info.kind) + " info, not a FUNCTION");
    }
    return Pap.ofFunction(info);
  }

  /** A closure slot may expose only the exact, positive-arity function recorded for its binding identity. */
  private Object closureFunctionValue(String ownerModule, String key, int label) throws Refused {
    Info info = ownerInfo("closure slot ", key, ownerModule, key, label);
    String pk = prettyKey(key);
    if (!pk.equals(info.name)) {
      throw new Refused("closure slot " + pk + " label resolves to " + info.name);
    }
    if (info.kind != Abi.FUNCTION) {
      throw new Refused("closure slot " + pk + " labels a " + infoKindName(info.kind) + " info, not a FUNCTION");
    }
    if (info.formalArity < 1) {
      throw new Refused("closure slot " + pk + " labels a function with formal arity " + info.formalArity);
    }
    return Pap.ofFunction(info);
  }

  /** The owner's info for a manifest label; a label the code does not have is a typed refusal, never unchecked. */
  private Info ownerInfo(String context, String ownerModule, String key, int label) throws Refused {
    Code owner = instances.get(ownerModule);
    if (owner == null) {
      throw new Refused(
          context + " names " + prettyKey(key) + ", whose owner " + ownerModule + " was never instantiated");
    }
    try {
      Info info = owner.info(label);
      if (info == null) {
        throw new Refused(context + " names " + prettyKey(key) + ", which labels no info in " + ownerModule);
      }
      return info;
    } catch (RuntimeException e) {
      throw new Refused(context + " names " + prettyKey(key) + ", which labels no info in " + ownerModule);
    }
  }

  private Info ownerInfo(String contextPrefix, String contextKey, String ownerModule, String key, int label)
      throws Refused {
    Code owner = instances.get(ownerModule);
    if (owner == null) {
      throw new Refused(
          contextPrefix + prettyKey(contextKey) + " names " + prettyKey(key) + ", whose owner " + ownerModule
              + " was never instantiated");
    }
    try {
      Info info = owner.info(label);
      if (info == null) {
        throw new Refused(
            contextPrefix + prettyKey(contextKey) + " names " + prettyKey(key) + ", which labels no info in "
                + ownerModule);
      }
      return info;
    } catch (RuntimeException e) {
      throw new Refused(
          contextPrefix + prettyKey(contextKey) + " names " + prettyKey(key) + ", which labels no info in "
              + ownerModule);
    }
  }

  private static String infoKindName(int kind) {
    return switch (kind) {
      case Abi.FUNCTION -> "FUNCTION";
      case Abi.RETURN_POINT -> "RETURN_POINT";
      case Abi.JOIN -> "JOIN";
      case Abi.CONSTRUCTOR -> "CONSTRUCTOR";
      case Abi.STOP -> "STOP";
      case Abi.THUNK -> "THUNK";
      case Abi.PAP -> "PAP";
      case Abi.BLACKHOLE -> "BLACKHOLE";
      case Abi.INDIRECTION -> "INDIRECTION";
      default -> "kind-" + kind;
    };
  }

  /**
   * Record the deferred fill for a CAF static: a cross-module fill for a reachable foreign CAF, an identity assert
   * for a reachable own CAF. An unreached CAF stays unresolved.
   */
  private void cafSlot(String module, int index, String sk, List<CafFill> cafFills, List<OwnCaf> ownCafs)
      throws Refused, Json.Refused {
    if (!reachable.contains(sk)) {
      return;
    }
    Binding target = bindings.get(sk);
    if (target == null) {
      throw new Refused("missing identity " + prettyKey(sk));
    }
    Object kind = target.entry().get("kind");
    if ("refused".equals(kind)) {
      throw new Refused(
          "reachable binding " + pretty(target.entry().get("id")) + " is refused: " + target.entry().get("refusal"));
    }
    if (!"caf".equals(kind)) {
      throw new Refused("static " + prettyKey(sk) + " is declared a CAF but " + target.module() + " binds it as " + kind);
    }
    int label = Json.num(target.entry().get("label"), "label");
    if (target.module().equals(module)) {
      ownCafs.add(new OwnCaf(index, sk, label));
    } else {
      cafFills.add(new CafFill(index, target.module(), sk, label));
    }
  }

  /**
   * Validate deferred static constructors: an iterative Tarjan walk over the static-to-static edges, visiting slots
   * in manifest order and arguments in field order, like the old builder. Every static-defect check runs here, in
   * {@link #plan}, before any class is instantiated (XS-3): the definition exists, the constructor is known, argument
   * counts and representations agree, words are in range, and every reference target resolves to a flavor (nullary,
   * address, function, CAF, or static constructor) from its binding's manifest kind (XS-7). Owners of function, CAF
   * and static targets join {@code owners} (XS-4). A cycle spanning modules is refused (SCC-D3); an intra-module
   * cycle is admitted for the holder build. Completion order is dependency-first, which {@link #fillCafs} builds
   * directly.
   *
   * <p>A chain of top-level constructors can be longer than the Java stack allows (periodic review H1): no recursion.
   *
   * <p>The walk state lives in Linker fields shared across calls (XC-1), so a static completed while validating an
   * earlier module is never visited twice: a later call reaching it finds it indexed but off the node stack — a
   * cross-edge to an already-output SCC — and ignores the edge. Every static is therefore built exactly once; {@link
   * #buildStatic} additionally refuses a second build of any key.
   */
  private void validateStatics(List<String> roots, Set<String> owners) throws Refused, Json.Refused {
    Map<String, Integer> index = tarjanIndex;
    Map<String, Integer> lowlink = tarjanLowlink;
    Set<String> onStack = tarjanOnStack;
    List<String> nodeStack = tarjanNodeStack;
    Deque<TarjanFrame> work = new ArrayDeque<>();
    for (String root : roots) {
      if (staticPlans.containsKey(root)) {
        continue;
      }
      work.push(new TarjanFrame(root, firstVisit(root, owners)));
      while (!work.isEmpty()) {
        TarjanFrame f = work.peek();
        if (f.next < f.successors.size()) {
          String s = f.successors.get(f.next++);
          if (!index.containsKey(s)) {
            work.push(new TarjanFrame(s, firstVisit(s, owners)));
          } else if (onStack.contains(s)) {
            lowlink.put(f.key, Math.min(lowlink.get(f.key), index.get(s)));
          }
          continue;
        }
        work.pop();
        if (!work.isEmpty()) {
          String parent = work.peek().key;
          lowlink.put(parent, Math.min(lowlink.get(parent), lowlink.get(f.key)));
        }
        if (lowlink.get(f.key).equals(index.get(f.key))) {
          List<String> scc = new ArrayList<>();
          String w;
          do {
            w = nodeStack.remove(nodeStack.size() - 1);
            onStack.remove(w);
            scc.add(w);
          } while (!w.equals(f.key));
          boolean selfLoop = staticPlans.get(f.key).args().stream()
              .anyMatch(a -> a.flavor == StaticArg.STATIC && a.key.equals(f.key));
          if (scc.size() == 1 && !selfLoop) {
            buildOrder.add(scc);
            continue;
          }
          // A cycle: admitted only when every member lives in one module
          // (XS-OD-2). Members build in sorted order; a field naming a
          // same-group member not yet built holds a link holder (XR-3).
          String home = null;
          boolean crossModule = false;
          for (String m : scc) {
            String owner = bindings.get(m).module();
            if (home == null) {
              home = owner;
            } else if (!home.equals(owner)) {
              crossModule = true;
            }
          }
          if (crossModule) {
            throw new Refused("cyclic top-level constructors: " + prettyKey(f.key));
          }
          scc.sort(null);
          buildOrder.add(scc);
        }
      }
    }
  }

  private final Map<String, Map<String, Map<String, Object>>> staticDefsByModule = new HashMap<>();

  private Map<String, Map<String, Object>> moduleStaticDefs(String module)
      throws Refused, Json.Refused {
    Map<String, Map<String, Object>> map = staticDefsByModule.get(module);
    if (map != null) {
      return map;
    }
    map = new HashMap<>();
    for (Object d : Json.arr(manifests.get(module).get("static_defs"), "static_defs")) {
      Map<String, Object> dm = Json.obj(d, "static_def");
      // D-182: same missing-id refusal as constructors/bindings — a null id
      // must be Refused, never IllegalArgumentException from Json.render.
      Object staticDefIdRaw = dm.get("id");
      if (staticDefIdRaw == null) {
        throw new Refused("static definition in module " + module + " is missing id");
      }
      String dk = key(staticDefIdRaw);
      if (map.put(dk, dm) != null) {
        throw new Refused("duplicate static definition " + prettyKey(dk));
      }
    }
    staticDefsByModule.put(module, map);
    return map;
  }

  /**
   * First visit to a static: run every check, resolve every argument, record its plan. Returns its static successors
   * in field order. Targets are resolved before the reference-in-word check, like the old builder.
   */
  private List<String> firstVisit(String k, Set<String> owners) throws Refused, Json.Refused {
    Binding b = bindings.get(k);
    if (b == null) {
      throw new Refused("missing identity " + prettyKey(k));
    }
    Map<String, Object> def = moduleStaticDefs(b.module()).get(k);
    if (def == null) {
      throw new Refused("reachable binding " + prettyKey(k) + " is not a static constructor");
    }
    // D-182: a missing "con" must be Refused like any other malformed
    // static definition, never IllegalArgumentException from Json.render.
    Object conRaw = def.get("con");
    if (conRaw == null) {
      throw new Refused("static " + prettyKey(k) + " is missing its constructor");
    }
    String conKey = key(conRaw);
    Info info = constructors.get(conKey);
    List<Object> reps = constructorReps.get(conKey);
    if (info == null || reps == null) {
      throw new Refused("static " + prettyKey(k) + " names unknown constructor " + prettyKey(conKey));
    }
    List<Object> args = Json.arr(def.get("args"), "args");
    // C1: args length must match field_reps (undersized linked; oversized threw unchecked).
    if (args.size() != reps.size()) {
      throw new Refused("static " + prettyKey(k) + " has " + args.size() + " args for " + reps.size() + " fields");
    }
    List<StaticArg> resolved = new ArrayList<>(args.size());
    List<String> successors = new ArrayList<>();
    for (int i = 0; i < args.size(); i++) {
      Map<String, Object> am = Json.obj(args.get(i), "arg");
      String repName = Json.str(reps.get(i), "rep");
      boolean ref = repCode(repName) == Abi.REP_REF;
      if (am.containsKey("null_addr")) {
        // Static null address marker: exact singleton {"null_addr":true}
        // in an EXACT addr field (rep name, not generic REF). Anything
        // else is refused; materialization is Addr.nullAddr() only.
        if (am.size() != 1 || !Boolean.TRUE.equals(am.get("null_addr"))) {
          throw new Refused("static " + prettyKey(k) + " has a malformed null-addr marker");
        }
        if (!"addr".equals(repName)) {
          throw new Refused("static " + prettyKey(k) + " puts a null address in a non-addr field");
        }
        resolved.add(StaticArg.target(StaticArg.NULL_ADDR, null, null, -1));
        continue;
      }
      if (am.containsKey("word")) {
        // C1: a word in a reference field was accepted and shifted ConN lanes.
        if (ref) {
          throw new Refused("static " + prettyKey(k) + " puts a word in a reference field");
        }
        long word = parseWord(Json.str(am.get("word"), "word"));
        // N2: sub-word reps must be in range (word8 "300" was accepted).
        checkWordRange(word, repName, k);
        resolved.add(StaticArg.word(word));
        continue;
      }
      if (am.containsKey("label")) {
        // ADR 0015 v5: function-label literals in static constructors
        // materialize to their token addresses. Names match strictly
        // (the two LibdwDisabled finalizer labels); anything else, or a
        // label in a value field, is refused. D-090: the disabled stubs
        // apply to function labels only (matching
        // Codegen.loadLabelLiteral); a recorded data "what" routes to
        // native resolution. Legacy manifests record no "what" and keep
        // the stub behavior.
        if (!ref) {
          throw new Refused("static " + prettyKey(k) + " puts a label in a value field");
        }
        String name = Json.str(am.get("label"), "label");
        Object whatObj = am.get("what");
        String what = whatObj instanceof String s ? s : null;
        boolean isFunction = what == null || "function".equals(what);
        if ((!isFunction
                || (!"libdwPoolRelease".equals(name) && !"backtraceFree".equals(name)))
            && !(Boolean.getBoolean("ghcjvm.allowUserFfi")
                && !name.isEmpty()
                && !"enabled_capabilities".equals(name)
                && (isFunction || "data".equals(what)))) {
          throw new Refused("static " + prettyKey(k) + " names unknown label " + name);
        }
        if (what != null && !"function".equals(what) && !"data".equals(what)) {
          throw new Refused("static " + prettyKey(k) + " names unknown label " + name);
        }
        resolved.add(StaticArg.label(name, what));
        continue;
      }
      // D-182: a missing "static" reference must be Refused, never
      // IllegalArgumentException from Json.render(null).
      Object argStaticRaw = am.get("static");
      if (argStaticRaw == null) {
        throw new Refused("static " + prettyKey(k) + " has an arg without a static reference");
      }
      String ak = key(argStaticRaw);
      String argKind = Json.str(am.get("kind"), "kind");
      StaticArg resolvedArg;
      if (argKind.equals("constructor")) {
        nullaryValue(ak);
        resolvedArg = StaticArg.target(StaticArg.NULLARY, ak, null, -1);
      } else if (argKind.equals("addr")) {
        addrValue(ak);
        resolvedArg = StaticArg.target(StaticArg.ADDR, ak, null, -1);
      } else {
        Binding target = bindings.get(ak);
        if (target == null || !reachable.contains(ak)) {
          throw new Refused("static " + prettyKey(k) + " refers to an unavailable static");
        }
        Object targetKind = target.entry().get("kind");
        if ("function".equals(targetKind)) {
          owners.add(target.module());
          resolvedArg =
              StaticArg.target(StaticArg.FUNC, ak, target.module(), Json.num(target.entry().get("label"), "label"));
        } else if ("caf".equals(targetKind)) {
          owners.add(target.module());
          resolvedArg =
              StaticArg.target(StaticArg.CAF, ak, target.module(), Json.num(target.entry().get("label"), "label"));
        } else if ("static".equals(targetKind)) {
          owners.add(target.module());
          resolvedArg = StaticArg.target(StaticArg.STATIC, ak, target.module(), -1);
          successors.add(ak);
        } else if ("refused".equals(targetKind)) {
          throw new Refused("reachable binding " + pretty(target.entry().get("id")) + " is refused: "
              + target.entry().get("refusal"));
        } else {
          throw new Refused("static " + prettyKey(k) + " names " + prettyKey(ak) + " as a binding but "
              + target.module() + " binds it as " + targetKind);
        }
      }
      if (!ref) {
        throw new Refused("static " + prettyKey(k) + " puts a reference in a word field");
      }
      resolved.add(resolvedArg);
    }
    staticPlans.put(k, new StaticPlan(info, List.copyOf(resolved), conKey));
    tarjanIndex.put(k, tarjanNextIndex);
    tarjanLowlink.put(k, tarjanNextIndex);
    tarjanNextIndex++;
    tarjanOnStack.add(k);
    tarjanNodeStack.add(k);
    return successors;
  }

  /** The shared value of a nullary constructor. */
  private Con nullaryValue(String k) throws Refused, Json.Refused {
    Info info = constructors.get(k);
    if (info == null) {
      throw new Refused("missing constructor " + prettyKey(k));
    }
    if (info.fieldCount() != 0) {
      throw new Refused("constructor " + prettyKey(k) + " has " + info.fieldCount()
          + " fields; a nullary value requires 0");
    }
    Con value = nullary.computeIfAbsent(k, x -> {
      Con v = Con.make(info, Con.EMPTY_WORDS, Con.EMPTY_REFS);
      v.markGuestStatic();
      return v;
    });
    // Wave 22B: publish the canonical nullary value the array path delivers,
    // so CONSTANT_Dynamic sites resolve to the identical object. Shared
    // INTLIKE/CHARLIKE cache occupants never publish: each array-path static
    // mints its own fresh carrier for those shapes, so no single object is
    // the array path's answer.
    if (!Con.isSharedStaticBox(value)) {
      LinkerCondyBootstrap.publish(k, value);
    }
    return value;
  }

  /**
   * Register a {@link CafBootstrap} call site so unit re-initialization can
   * unseal it (Wave 22B, ADR 0012 §1a, ADR 0013 L4/L5). The compiler emits
   * one site per CAF load behind
   * {@code -Dghcjvm.codegen.cafBootstrap=true}; every site registers at
   * bootstrap time.
   */
  public static void registerCafSite(CallSite site) {
    if (site instanceof CafBootstrap.CafSite cafSite) {
      CafBootstrap.register(cafSite);
    } else {
      throw new IllegalArgumentException(
          "Linker.registerCafSite requires a CafBootstrap.CafSite");
    }
  }

  /**
   * Unseal every registered {@link CafBootstrap} site back to its slow path.
   * Call when a unit's CAFs are reset, unloaded, or re-initialized: sealed
   * constants from the previous incarnation must never survive (INV-RTS-003).
   */
  public static void resetCafSites() {
    CafBootstrap.resetAll();
  }

  /**
   * Representation code for a manifest field; unknown names are a typed refusal
   * (RC-9), not {@link IllegalArgumentException}.
   */
  static byte repCode(String rep) throws Refused {
    return switch (rep) {
      case "lifted", "unlifted", "boxed", "addr" -> Abi.REP_REF;
      case "int", "int64" -> Abi.REP_INT;
      case "word", "word64" -> Abi.REP_WORD;
      case "int8" -> Abi.REP_INT8;
      case "int16" -> Abi.REP_INT16;
      case "int32" -> Abi.REP_INT32;
      case "word8" -> Abi.REP_WORD8;
      case "word16" -> Abi.REP_WORD16;
      case "word32" -> Abi.REP_WORD32;
      case "double" -> Abi.REP_DOUBLE;
      case "float" -> Abi.REP_FLOAT;
      default -> throw new Refused("representation " + rep);
    };
  }

  /**
   * Build and attach the constructor heap-info descriptor for one
   * canonical manifest Info (Goal 0028 heap seam): pointer/payload
   * counts and field offsets from the exact manifest {@code field_reps}
   * (never name parsing), the pinned native constructor type, the
   * canonical info-table image, and binder-derived IPE provenance from
   * the structured constructor id. Best-effort: any unsupported shape
   * leaves the descriptor unavailable (null) instead of failing the
   * link — consumers refuse, nothing is inferred. The manifest tag is
   * 1-based; the native image carries the zero-based tag. Non-pointer
   * counts are PACKED WORDS from the pinned size rule (never field
   * counts): four {@code Int8} fields are one non-pointer word, and an
   * ordinary nullary carries one payload word.
   */
  private static void attachHeapInfo(Info info, Map<String, Object> cm) {
    final int ptrs;
    final int nonptrWords;
    final int[] offsets;
    final int nativeType;
    final int zeroTag;
    try {
      int p = 0;
      int fields = info.fieldCount();
      for (int i = 0; i < fields; i++) {
        if (info.fieldIsClosure(i)) {
          p++;
        }
      }
      int payloadWords = HeapClosureOps.constructorSizeWords(info) - HeapClosureOps.HEADER_WORDS;
      int np = payloadWords - p;
      int[] off = HeapClosureOps.fieldOffsets(info);
      int nt = Info.constrNativeType(p, np);
      int zt = info.tag - 1;
      ptrs = p;
      nonptrWords = np;
      offsets = off;
      nativeType = nt;
      zeroTag = zt;
    } catch (IllegalStateException e) {
      // Heap info unavailable for this descriptor; the link stands.
      return;
    }
    // OPT-14: defer the native info-table image (and its IPE publication)
    // to the first heapInfo() query so cold start never materializes
    // images for unreachable constructors. Only cheap Java layout facts
    // are computed here; structured IPE identity is extracted eagerly so
    // the deferred factory retains small strings, never the manifest map.
    String ipeUnit = null;
    String ipeModule = null;
    String ipeName = null;
    try {
      Map<String, Object> id = Json.obj(cm.get("id"), "id");
      ipeUnit = Json.str(id.get("unit"), "unit");
      ipeModule = Json.str(id.get("module"), "module");
      ipeName = Json.str(id.get("name"), "name");
    } catch (IllegalStateException | Json.Refused ignored) {
      // Provenance unavailable; the deferred descriptor stands alone.
    }
    final String fUnit = ipeUnit;
    final String fModule = ipeModule;
    final String fName = ipeName;
    final int[] fOffsets = offsets;
    try {
      info.attachHeapInfoLazy(() -> {
        try {
          StackDecodeItbl.ImagePair image =
              StackDecodeItbl.imageForConstructor(info, ptrs, nonptrWords, zeroTag, nativeType);
          if (fUnit != null && fModule != null && fName != null) {
            try {
              IpeRegistry.publish(
                  image.keyAddr, fModule + "." + fName, "", fName, fUnit, fModule, "", "", nativeType);
            } catch (RuntimeException ignored) {
              // Provenance best-effort; the descriptor stands alone.
            }
          }
          return new Info.HeapInfo(
              image.structAddr, image.keyAddr, nativeType, zeroTag, ptrs, nonptrWords, fOffsets);
        } catch (StackClone.CloneFailedException | IllegalStateException materializeFailed) {
          return null;
        }
      });
    } catch (IllegalStateException | NullPointerException alreadyAttached) {
      // Descriptor already present; the link stands.
    }
  }

  /**
   * GHC root-main identity in a home-unit {@code main} document (spec V3.2).
   */
  private static boolean rootMain(Map<String, Object> manifest, Map<String, Object> id) {
    return "main".equals(manifest.get("unit"))
        && "main".equals(id.get("unit"))
        && ":Main".equals(id.get("module"))
        && "main".equals(id.get("name"))
        && "v".equals(id.get("ns"))
        && !id.containsKey("ord");
  }

  /** Static Addr# bytes recorded on an {@code addr} binding. */
  private Object addrValue(String k) throws Refused, Json.Refused {
    Object done = staticValues.get(k);
    if (done != null) {
      return done;
    }
    if (!reachable.contains(k)) {
      throw new Refused("static address " + prettyKey(k) + " is not reachable");
    }
    Binding b = bindings.get(k);
    if (b == null || !"addr".equals(b.entry().get("kind"))) {
      throw new Refused("static address " + prettyKey(k) + " is not an addr binding");
    }
    Object raw = b.entry().get("bytes");
    if (!(raw instanceof String hex)) {
      throw new Refused("static address " + prettyKey(k) + " has no bytes");
    }
    byte[] bytes;
    if ((hex.length() & 1) != 0 || !hex.equals(hex.toLowerCase(java.util.Locale.ROOT))) {
      throw new Refused("static address " + prettyKey(k) + " has bytes that are not even-length lowercase hex");
    }
    try {
      bytes = HexFormat.of().parseHex(hex);
    } catch (IllegalArgumentException ex) {
      throw new Refused("static address " + prettyKey(k) + " has bytes that are not even-length lowercase hex");
    }
    // The Linker never alters Addr bytes: ordinary string literals keep
    // their exact bytes, and SrcLoc file normalization (when needed) is
    // applied at compile time in Codegen's manifest only.
    Addr value = Addr.staticBytes(bytes);
    staticValues.put(k, value);
    return value;
  }

  /**
   * Token address for a static-constructor label literal, by strict name.
   * Planning already refused every other name; the guard stays as a
   * backstop so an unknown label can never materialize.
   */
  private static Object labelValue(String key, String name, String what) throws Refused {
    // D-090: the disabled stubs apply to function labels only, matching
    // Codegen.loadLabelLiteral. A recorded data "what" resolves natively via
    // MallocOps.resolveLabel under allowUserFfi; legacy manifests with no
    // "what" check the native symbol first and resolve it when present.
    boolean isFunction = what == null || "function".equals(what);
    boolean allowUserFfi = Boolean.getBoolean("ghcjvm.allowUserFfi");
    if (allowUserFfi && "data".equals(what) && name != null && !name.isEmpty()) {
      return resolveUserLabel(key, name);
    }
    if (isFunction) {
      if ("libdwPoolRelease".equals(name)) {
        return LibdwDisabled.poolReleaseAddress();
      }
      if ("backtraceFree".equals(name)) {
        return LibdwDisabled.backtraceFreeAddress();
      }
    }
    if (allowUserFfi && what == null && name != null && !name.isEmpty()) {
      if (MallocOps.findSymbolOpt(name).isPresent()) {
        return resolveUserLabel(key, name);
      }
    }
    if (allowUserFfi
        && name != null
        && !name.isEmpty()
        && !"enabled_capabilities".equals(name)
        && (isFunction || "data".equals(what))) {
      return resolveUserLabel(key, name);
    }
    throw new Refused("static " + prettyKey(key) + " names unknown label " + name);
  }

  /**
   * D-169: user-FFI data/function label resolution. A missing native symbol
   * surfaces from {@link MallocOps#resolveLabel} as {@code
   * IllegalStateException}; link-time callers need the checked {@link
   * Refused}, never the unchecked failure.
   */
  private static Object resolveUserLabel(String key, String name) throws Refused {
    try {
      return MallocOps.resolveLabel(name);
    } catch (IllegalStateException e) {
      throw new Refused(
          "static " + prettyKey(key) + " names unknown label " + name);
    }
  }

  private static long parseWord(String text) throws Refused {
    try {
      return Long.parseLong(text);
    } catch (NumberFormatException e) {
      throw new Refused("word " + text);
    }
  }

  /** N2: refuse a static word literal outside the named sub-word representation. */
  private static void checkWordRange(long word, String rep, String staticKey) throws Refused {
    boolean ok = switch (rep) {
      case "word8" -> word >= 0 && word <= 0xffL;
      case "word16" -> word >= 0 && word <= 0xffffL;
      case "word32" -> word >= 0 && word <= 0xffffffffL;
      case "int8" -> word >= Byte.MIN_VALUE && word <= Byte.MAX_VALUE;
      case "int16" -> word >= Short.MIN_VALUE && word <= Short.MAX_VALUE;
      case "int32" -> word >= Integer.MIN_VALUE && word <= Integer.MAX_VALUE;
      case "float" -> word >= 0 && word <= 0xffffffffL;
      default -> true; // int/int64/word/word64/double: full signed long from parseWord
    };
    if (!ok) {
      throw new Refused("static " + prettyKey(staticKey) + " word " + word + " is out of range for " + rep);
    }
  }

  /** Internal class prefix for unit/module, matching the compiler's {@code classNameOf}. */
  static String modulePrefix(String unit, String module) {
    return UnitPaths.modulePrefix(unit, module);
  }

  /**
   * D-182: every manifest identity site (bindings, constructors,
   * static_defs, imports, statics slots, con refs, arg static refs) funnels
   * through here. A missing id ({@code null}) or a non-canonical id (which
   * {@link Json#render} refuses with {@code IllegalArgumentException}) is a
   * link {@link Refused}, never an unchecked exception.
   */
  private static String key(Object id) throws Refused {
    if (id == null) {
      throw new Refused("manifest missing or invalid id");
    }
    try {
      return Json.render(id);
    } catch (IllegalArgumentException e) {
      throw new Refused("manifest missing or invalid id");
    }
  }

  private static String pretty(Object id) {
    if (id instanceof Map<?, ?> m) {
      String base = m.containsKey("module") ? m.get("module") + "." + m.get("name") : String.valueOf(m.get("name"));
      return m.containsKey("ord") ? base + "#" + m.get("ord") : base;
    }
    return String.valueOf(id);
  }

  private static String prettyKey(String k) {
    try {
      // D-062: bound the reparse like the constructor parse so a deep key
      // text refuses with nesting-deeper-than-128 instead of overflowing.
      return pretty(Json.parse(k.getBytes(StandardCharsets.UTF_8), Json.MAX_MANIFEST_DEPTH));
    } catch (Json.Refused e) {
      return k;
    }
  }
}
