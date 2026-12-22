// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.classfile.Attribute;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.attribute.UnknownAttribute;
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
 *
 * <p>Note [B3 Message Link Inline Budget]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * The hot linker/loader/message/native-segment dispatch and gate entries
 * stay within HotSpot C2 {@code FreqInlineSize} (325 B, measured from the
 * real compiled {@code .class} bytes by
 * {@code PerfRtsMessageLinkB3Check}) with zero {@code invokedynamic}
 * string concatenation and zero {@code new} allocations on the success
 * path: {@link NandResume#run}, {@link NandResume#info(int)},
 * {@link NativeSegment#fill}, {@link IpeOps#lookup}, {@link Loader#verify},
 * {@link Loader#load}, and {@link LinkerCondyBootstrap#bootstrap}. Every
 * cold diagnostic/refusal string assembly on those paths (NAND label
 * refusals, IPE range refusals, the install-lane null-cell and
 * use-after-close refusals, the condy null-triple refusal) lives in
 * explicitly cold private static builders reached only after the gate
 * fails; every refusal message is byte-identical to the pre-B3 inline
 * string. No per-touch temporary collection or map is added: the IPE-D1
 * carry still builds exactly one install map, the loader companion index
 * stays cached, the direct-worker owner set stays lazy (null until the
 * first hit), and the link-time registries keep their exact key formats
 * ({@code module + "." + key} CAF keys, {@code "#$code"} singletons, the
 * {@code \0}-joined verified-set key built once in
 * {@code Loader.verifiedKey}). VarHandle/JMM ordering (F-A2 install
 * order, IPE-D1 carry), the exact {@code Loader.check} accept/refuse
 * behavior, CAF key formats, and INV-STACK-001..005 are unchanged.
 * 100% general-purpose: no workload, symbol, or constant special-casing,
 * zero new flags.
 */
public final class Linker {
  /** A link refusal. */
  public static final class Refused extends Exception {
    @java.io.Serial private static final long serialVersionUID = 1L;

    public Refused(String message) {
      super(diag(message));
    }
  }

  /*
   * Note [Link Cold Refusal and Shape Outlining]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The per-touch entries (lazy import/CAF enter, proxies, fill
   * lookups, per-binding shape checks) stay on the C2 `FreqInlineSize`
   * fast path (`Code` length `<= 325`B, zero `invokedynamic` string
   * concatenations): every `throw` legs' string building moved into
   * the `refused` / `rejected` / `jsonRefused` / `illegalState` /
   * `illegalArg` builders below, which the hot methods reach only
   * after the miss/mismatch is established. A `+` chain `a + b + c`
   * is exactly sequential `StringBuilder.append` calls in the same
   * order with the same `String.valueOf` rendering (including `null`
   * and primitives), so every message is byte-identical; exception
   * types, check order, and link semantics are unchanged. The
   * plan-time planners (`visit`, `firstVisit`, `validateStatics`,
   * `buildStatic`, `fillOneModule`, `emitWiredImage*`, `check` entry
   * shape walks) run once per link and keep their exact behavior
   * untouched beyond the same mechanical throw-leg move. Eager
   * `context` strings on fill paths stay as-is (link-time cold).
   */

  /**
   * Diagnostic rendering of a refusal message: qualified (unit, module)
   * identities embed a NUL separator internally ({@code module\0unit}),
   * and hostile identity fields can carry raw NULs. Messages go to
   * stderr / C-string consumers, so every NUL renders as '.' (the
   * module-first form keeps the bare module a prefix, preserving every
   * asserted diagnostic substring). NUL-free messages — the overwhelming
   * majority — are returned unchanged.
   */
  private static String diag(String message) {
    return message == null || message.indexOf('\u0000') < 0
        ? message
        : message.replace('\u0000', '.');
  }

  /** Cold `Refused` builder: sequential appends, identical rendering to `+` modulo {@link #diag}. */
  private static Refused refused(Object... parts) {
    StringBuilder sb = new StringBuilder();
    for (Object part : parts) {
      sb.append(part);
    }
    return new Refused(sb.toString());
  }

  /** Cold `Loader.Rejected` builder: sequential appends, identical rendering modulo {@link #diag}. */
  private static Loader.Rejected rejected(Object... parts) {
    StringBuilder sb = new StringBuilder();
    for (Object part : parts) {
      sb.append(part);
    }
    return new Loader.Rejected(diag(sb.toString()));
  }

  /** Cold `Json.Refused` builder: sequential appends, identical rendering modulo {@link #diag}. */
  private static Json.Refused jsonRefused(Object... parts) {
    StringBuilder sb = new StringBuilder();
    for (Object part : parts) {
      sb.append(part);
    }
    return new Json.Refused(diag(sb.toString()));
  }

  /** Cold `IllegalStateException` builder: sequential appends, identical rendering modulo {@link #diag}. */
  private static IllegalStateException illegalState(Object... parts) {
    StringBuilder sb = new StringBuilder();
    for (Object part : parts) {
      sb.append(part);
    }
    return new IllegalStateException(diag(sb.toString()));
  }

  /** Cold `IllegalStateException` builder with a cause. */
  private static IllegalStateException illegalStateCause(Throwable cause, Object... parts) {
    StringBuilder sb = new StringBuilder();
    for (Object part : parts) {
      sb.append(part);
    }
    return new IllegalStateException(diag(sb.toString()), cause);
  }

  /** Cold `IllegalArgumentException` builder: sequential appends, identical rendering modulo {@link #diag}. */
  private static IllegalArgumentException illegalArg(Object... parts) {
    StringBuilder sb = new StringBuilder();
    for (Object part : parts) {
      sb.append(part);
    }
    return new IllegalArgumentException(diag(sb.toString()));
  }

  /*
   * Note [Exact Unit-Module Link Identity]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Every internal module key in this linker is the qualified identity
   * {@code module \u0000 unit} (see {@link #qmid}), never the bare module
   * name: two Backpack instantiations (or two packages) can carry the same
   * module — bkprun04 instantiates P twice, TH and System.FilePath can
   * coexist from two units — and the bare name silently merged or refused
   * them ("duplicate manifest for module P"). Manifests, manifest-byte
   * caches, plans, instances, import tables, SCC membership, lazy scopes
   * and every owned-binding owner are keyed by the qualified identity;
   * binding/constructor/static keys already render the full identity
   * (unit included) and stay exact. The module-first encoding keeps every
   * pre-existing diagnostic substring ("module A", "B.g") byte-identical:
   * the bare module is always a prefix of the qualified key. Bare-name
   * public lookups ({@link #link(String, String, int, List, List)},
   * {@code findEntry}) resolve only when exactly one unit exports the
   * name and refuse ambiguous unqualified picks; the explicit-unit
   * overloads ({@link #link(String, String, String, int, List, List)},
   * {@code findEntry(String, String, String)}) disambiguate. The
   * wired image predates qualified identities (its table is bare module
   * names and no new schema is permitted), so emitting one for a link
   * whose planned modules share a bare name across units refuses
   * fail-closed instead of writing a corrupt table; the validating link
   * is unaffected. Guest CAF registry keys stay byte-identical
   * ({@link #cafKey} strips the qualifier), except that a unit-less
   * CAF key whose bare module is carried by another unit in the same
   * link refuses as an ambiguous alias ({@link #exactCafKey}) rather
   * than silently sharing the first unit's cell. The public shard
   * snapshots keep returning bare module names while the internal
   * shard sets and counts use the exact qualified identities.
   */

  /** Qualified internal module identity {@code module \u0000 unit} (module-first, see Note [Exact Unit-Module Link Identity]). */
  private static String qmid(String unit, String module) {
    return module + "\u0000" + unit;
  }

  /** Bare module name of an internal identity (identity on already-bare names). */
  private static String moduleName(String id) {
    int cut = id.indexOf('\u0000');
    return cut < 0 ? id : id.substring(0, cut);
  }

  /** Owning unit of an internal identity, or "" for an already-bare name. */
  private static String unitName(String id) {
    int cut = id.indexOf('\u0000');
    return cut < 0 ? "" : id.substring(cut + 1);
  }

  /** True when {@code id} is a qualified (unit, module) identity, not a bare name. */
  private static boolean isQualified(String id) {
    return id.indexOf('\u0000') >= 0;
  }

  /**
   * The {@link Binding} declared by one manifest: {@code module} is the
   * qualified (unit, module) identity of the declaring manifest
   * ({@link #qmid}), {@code unit} its unit component. Identity-module
   * comparisons against manifest ids use {@link #moduleName(String)}.
   */
  private record Binding(String module, String unit, Map<String, Object> entry) {}

  /**
   * Wave 35D v2: a plan-carried auxiliary extra root. Unlike {@link
   * Binding}, this carries no manifest map — the module, key, label,
   * kind, and name were recorded at emit time from digest-verified bytes,
   * so the cold fork registers extras without inflating any manifest.
   */
  private record FastExtraLink(String module, String key, int label, String kind, String name) {}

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
   * The shape is the recorded entry descriptor (v4 fast images; null on
   * validating links and older images): a deferred owner allocates a
   * demand-materializing cell from it instead of joining the wave.
   */
  private record CafFill(int index, String module, String key, int label, WiredImage.ImportShape shape) {}

  /**
   * A reachable own-CAF slot. The module's constructor already wrote the
   * registry resident; the fill pass writes the same resident again and
   * asserts identity, so the two writes are one logical writer (XR-7).
   * The shape is the recorded entry descriptor (v4 fast images; null on
   * validating links and older images), reused when re-emitting an image
   * from a fast link whose owner is still deferred.
   */
  private record OwnCaf(int index, String key, int label, WiredImage.ImportShape shape) {}

  /**
   * A reachable lifted binding value whose function PAP needs its owner's constructed instance. The shape is the
   * recorded entry descriptor (v4 fast images; null on validating links
   * and older images): a deferred owner builds an exact lazy proxy from
   * it instead of joining the wave.
   */
  private record ClosureFunctionFill(
      int index, String owner, String key, int label, WiredImage.ImportShape shape) {}

  /**
   * A reachable lifted CAF binding value; an owner module's slot still asserts its constructor-written resident.
   * The shape names the demand cell when the owner is deferred (v4 fast
   * images; null on validating links and older images).
   */
  private record ClosureCafFill(
      int index, String owner, String key, int label, WiredImage.ImportShape shape) {}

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

    /**
     * Recorded entry descriptor for FUNC/CAF args (v4 fast images; null
     * on validating links and older images): a deferred owner builds an
     * exact lazy proxy/cell from it instead of joining the wave.
     */
    final WiredImage.ImportShape shape;

    private StaticArg(int flavor, long word, String key, String owner, int label, String what,
        WiredImage.ImportShape shape) {
      this.flavor = flavor;
      this.word = word;
      this.key = key;
      this.owner = owner;
      this.label = label;
      this.what = what;
      this.shape = shape;
    }

    static StaticArg word(long word) {
      return new StaticArg(WORD, word, null, null, -1, null, null);
    }

    static StaticArg target(int flavor, String key, String owner, int label) {
      return new StaticArg(flavor, 0, key, owner, label, null, null);
    }

    static StaticArg target(int flavor, String key, String owner, int label,
        WiredImage.ImportShape shape) {
      return new StaticArg(flavor, 0, key, owner, label, null, shape);
    }

    static StaticArg label(String name, String what) {
      return new StaticArg(LABEL, 0, name, null, -1, what, null);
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

  private final Map<String, Map<String, Object>> manifests = new HashMap<>(256);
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
  private final Map<String, List<String>> manifestCandidates = new HashMap<>(256);
  /** Lazy-path manifest entry paths already fetched. */
  private final Set<String> fetchedManifests = new HashSet<>();
  /** Whether the FFI full-manifest fallback already ran (lazy path only). */
  private boolean allManifestsParsed = false;
  private final Map<String, Binding> bindings = new HashMap<>(4096);
  /*
   * OPT-14 binding indexes built once at construction so {@link #findEntry},
   * {@link #findRoot}, and {@link #reachExtraExceptionRoots} do not rescan
   * all bindings per lookup. Index misses fall back to the legacy linear
   * scan, so behavior is identical even for unindexable shapes. Structured
   * keys (never NUL-delimited strings) so embedded {@code \u0000} can never
   * collide.
   */
  /** Exact entry identity: (declaring unit, identity module, name) — never bare (module, name). */
  record EntryKey(String unit, String module, String name) {}

  /** Exact root identity; {@code declaringModule} is a qualified identity (see Note [Exact Unit-Module Link Identity]). */
  record RootKey(
      String declaringModule, String entity, String unit, String module, String name, String ns) {}

  /**
   * Content-keyed view over one identity map for {@link #keyCache}. Two
   * views are equal exactly when their maps carry the same mappings, and
   * then the canonical render is byte-identical (the renderer sorts any
   * unsorted map deterministically), so the cached string is always the
   * string a fresh render would produce. A map that mutates after caching
   * degrades to a redundant re-render, never to a wrong string: a lookup
   * hashes current content, so changed content misses and re-renders.
   */
  private record MapKeyView(Map<?, ?> id) {}

  private final Map<EntryKey, Binding> entryIndex = new HashMap<>(4096);
  private final Set<EntryKey> ambiguousEntries = new HashSet<>(256);
  private final Map<RootKey, Binding> rootIndex = new HashMap<>(1024);
  private final List<Binding> fstableExports = new ArrayList<>();
  /** OPT-14: memoized {@link #prettyKey} renders (parse once per distinct key). */
  private final Map<String, String> prettyCache = new HashMap<>(1024);
  /**
   * Cold-start render cache: the same binding/constructor/static identities
   * re-render once per link phase (reach, index, visit, static planning),
   * so the second and later renders of equal content reuse the first
   * render's string instead of re-walking the map and reallocating the
   * builder, escapes, and result. The miss path is exactly the legacy
   * render below, so emitted keys and every refusal are unchanged.
   */
  private final Map<MapKeyView, String> keyCache = new HashMap<>(4096);
  private final Map<String, Info> constructors = new HashMap<>(2048);
  private final Map<String, List<Object>> constructorReps = new HashMap<>(2048);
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
  private final Map<String, byte[]> lazyClassBytes = new HashMap<>(256);
  /** Wave 35C: exact class bytes by internal name (emit + boot compare). */
  private final Map<String, byte[]> classBytesByInternal = new HashMap<>(256);
  /** Wave 35C: exact manifest bytes by module (wired digest + emit). */
  private final Map<String, byte[]> linkJsonByModule = new HashMap<>(256);
  /**
   * Wave 39 cold-start: class bytes that already passed {@link Loader#check}
   * in {@link #verifyClassBytes}, keyed by internal name. Only the fetched
   * program-byte path records here (never parent bytes, never unchecked
   * companions), so {@link #requireLoader} may pre-seed the shared {@link
   * Loader} and skip the redundant define-time re-parse on identical
   * array references.
   */
  private final Map<String, byte[]> checkedBytes = new HashMap<>(256);
  /*
   * Note [Cold-Start Shared-Boot Parent-Byte Reuse]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * A shared-boot module's parent-loader bytes were inflated from the
   * parent resource stream and SHA-256-verified in the plan phase
   * (`verifyClassBytes`), then inflated and hashed a second time in
   * the define phase (`bootClassIfLoaded`) moments later. The cache
   * records the exact verified array per internal name so the define
   * phase reuses it instead of re-inflating and re-hashing, for
   * arbitrary modules (no workload-name, symbol, or constant
   * special-casing). Soundness: entries are recorded only after the
   * wired digest comparison AND `Loader.check` both pass on that
   * exact array within one `Linker` over its immutable jar view, so
   * the bytes cannot change between phases; a module whose verify
   * took any other path has no entry and keeps the legacy
   * inflate-compare behavior. The table is deliberately separate
   * from `checkedBytes` (which must stay program-bytes-only for the
   * `requireLoader` pre-seed soundness argument).
   */
  /**
   * Parent-loader bytes already digest-verified by {@link
   * #verifyClassBytes}, keyed by internal name (See Note [Cold-Start
   * Shared-Boot Parent-Byte Reuse]).
   */
  private final Map<String, byte[]> verifiedParentBytes = new HashMap<>(256);
  /**
   * Memoized expected {@code GhcForwarders} payload per module (null value
   * = module declares no marked definition; key present = computed).
   * Manifests are immutable after ingest, so one computation per module
   * serves both the lazy trusted-boot gate and the attribute check.
   */
  private final Map<String, byte[]> forwardedPayloads = new HashMap<>(256);
  /**
   * Whether each successfully indexed module declares any
   * {@code "forwarded":true} binding, recorded by {@link #indexManifest}
   * during the binding walk it already performs (key present = that walk
   * completed; manifests are immutable after ingest, and a duplicate
   * ingest refuses, so the recorded value cannot go stale). Lets
   * {@link #forwardedExpected} answer memoized modules in O(1) instead
   * of re-scanning every binding row; modules whose index never
   * completed (or never ran) keep the original scan fallback below.
   */
  private final Map<String, Boolean> forwardedKnown = new HashMap<>(256);
  /**
   * Wave 35D v2: manifest entry path by module (e.g. {@code
   * hs/main/Main.link.json}), recorded at ingest for the wired-image
   * manifest-path table and the fast-path digest verification.
   */
  private final Map<String, String> manifestEntryByModule = new HashMap<>(256);
  /**
   * Wave 35D v2: IPE provenance per constructor key, captured at index
   * time (the link-time {@link Info} retains only a lazy supplier whose
   * captured strings are not readable, so the emitter needs its own copy).
   * Each value is {@code [unit, module, name]} with nulls as "".
   */
  private final Map<String, String[]> constructorIpeByKey = new HashMap<>(2048);
  /**
   * Wave 35C pre-linked boot wiring (null when the jar carries no {@code
   * META-INF/ghcjvm/wired-image.bin}): per-module digests verified before
   * {@link Loader#check}, integer import-wiring cross-checks, and the
   * pre-verified boot-class fast path in {@link #defineModule}.
   */
  private final WiredImage.Image wired;
  /**
   * Wave 35D v2 fast-plan root context, recorded by a successful
   * validating {@code linkRoot}/{@code linkCafRoot} for {@link
   * #emitWiredImage} (null fields when the last link was not a
   * {@code linkRoot} run, or was a fast-plan run that reconstructed the
   * context from the image instead).
   */
  private String fastRootDeclaringModule = null;
  private String fastRootIdKey = null;
  private boolean fastRootIsCaf;
  private int fastEntryArity;
  private List<String> fastEntryArgReps = List.of();
  private List<String> fastEntryResultReps = List.of();
  private String fastEntryModule = null;
  private int fastEntryLabel;
  private String fastEntryKey = null;
  private String fastSecondModule = null;
  private int fastSecondLabel;
  /** Wave 35D v2: recorded extras (module names; indices resolved at emit). */
  private List<FastExtraLink> fastExtras = List.of();
  /**
   * Wave 35D v2: true while this linker's plans were populated from the
   * wired fast plan. Non-shared manifests still undergo forwarding
   * validation. The plan skips {@link #reach} and Tarjan {@code planStarts}.
   * {@link #checkFormalArity} and lazy materialization use its recorded
   * directs without traversing the binding graph again.
   */
  private boolean fastPlanActive = false;
  /** Wave 35D v2: recorded import directs for {@link #checkFormalArity}. */
  private List<WiredImage.FastDirect> fastDirects = List.of();
  /** Wave 35D v2: static key to owning module (lazy fill-skip equivalence). */
  private final Map<String, String> fastStaticHome = new HashMap<>(1024);
  /**
   * Wave 33D: integer-indexed fast-link side tables over the wired
   * module table ({@code 0..N-1} in {@link WiredImage#modules} order,
   * which the emitter sorts). The validating link and every test/debug
   * surface keep reading the canonical String-keyed maps ({@link
   * #plans}, {@link #instances}, {@link #sccOf}, {@link
   * #importTables}), which the fast wave populates in the same
   * statements; the define/fill/direct loops below index these arrays
   * instead of hashing module-name strings per slot. {@link CafRegistry}
   * keys stay {@code module + "." + key} strings: that format is a
   * load-time contract with guest bytecode ({@link CafBootstrap} key
   * construction) and cannot be renumbered soundly.
   */
  private List<String> fastTable = List.of();
  private final Map<String, Integer> fastIndexOf = new HashMap<>(256);
  private int[] fastSccOf = new int[0];
  private Plan[] fastPlans = new Plan[0];
  private Code[] fastCode = new Code[0];
  private Info[][] fastImportTables = new Info[0][];
  private boolean[] fastEager = new boolean[0];
  /**
   * Wave 33E-P2: per-module import shapes (v3 images), parallel to {@link
   * #fastTable}; a {@code null} slot list means the image carries no
   * shapes (v1/v2: every import stays eager), a {@code null} entry marks
   * a shape-absent slot (null dep: stays empty).
   */
  private final List<List<WiredImage.ImportShape>> fastImportShapes = new ArrayList<>();
  /**
   * Wave 33E-P2: pre-resolved integer import-dep indices, parallel to
   * {@code fastPlans} slots ({@code -1} for null deps). The define/fill
   * loops index these arrays instead of hashing dep names per slot.
   */
  private int[][] fastImportDepIdx = new int[0][];
  /**
   * Wave 33E-P2: SCC member indices, parallel to {@code plan.sccOrder}.
   * Wave 33G: only shape-absent (v1/v2) modules close over these —
   * defining or filling one member requires every intra-SCC sibling.
   * Shaped modules stay module-granular (same-wave imports resolve
   * directly, deferred ones through exact lazy proxies).
   */
  private final List<int[]> fastSccMembers = new ArrayList<>();
  /**
   * Wave 33F: per-module static-use homes, parallel to {@link #fastTable}.
   * Entry {@code i} lists the sorted module-table indices whose static
   * groups build a value used by one of module {@code i}'s statics slots
   * (a static USE names its defining home directly, unlike function/CAF
   * references, which resolve through lazy proxies/cells). The wave
   * closure pulls every listed home, so a wave's fill never observes a
   * null static slot. Derived at plan load from the slot lists plus the
   * group homes (present in every image version); orphan (home-less)
   * statics need no edge and are skipped.
   */
  private int[][] fastStaticUseHomes = new int[0][];
  /**
   * Wave 33G: per-module fill-once bitset, parallel to {@link #fastTable}.
   * A later demand wave skips modules an earlier wave already filled;
   * already-materialized import arrays still update through {@link
   * #patchWaveProxies} and CAF slots still share through the canonical
   * {@link CafRegistry} resident, so skipping the refill loses no patch.
   */
  private boolean[] fastFilled = new boolean[0];
  /**
   * Wave 33G: the wave currently being defined and filled ({@link
   * #fastEager} for the initial wave, the computed set for a demand
   * wave), or null outside a wave. Lets {@link #defineModuleAt} leave
   * same-wave imports blank for the fill to resolve directly (zero
   * proxy) while deferred out-of-wave imports install a {@link
   * LazyImportProxy} — intra-SCC slots included.
   */
  private boolean[] currentWaveBits = null;
  /**
   * Wave 33E-P2: installed lazy import proxies (identity map from proxy
   * {@code Info} to its deferred owner). Wave materialization patches
   * every materialized import array through this map so post-wave reads
   * hit the real entry directly.
   */
  private final Map<Info, LazyImportTarget> lazyImportProxies =
      new java.util.IdentityHashMap<>();
  /**
   * Wave 33D: true once the fast link's initial wave committed. {@link
   * #ownerInfo} demand-materializes only after this point; misses
   * during any wave stay fail-closed refusals (the eager closure is
   * provably complete, so a wave-time miss is a linker defect, never a
   * cold shard).
   */
  private boolean fastCommitted = false;
  /** Wave 33D: true while any link/materialize wave holds its stage. */
  private boolean inLinkWave = false;
  /**
   * Wave 35D v2: stashed fast extras whose owner is deferred in lazy mode
   * (the {@link Binding}-carrying {@link #pendingAuxExtras} equivalent for
   * plan-carried extras; fast extras never name foreign exports, so a
   * foreign-exporting jar always takes the v1 manifest path instead).
   */
  private final List<FastExtraLink> pendingFastExtras = new ArrayList<>();
  private final Set<String> reachable = new HashSet<>();
  /**
   * w274 (withFile001/hTell002): reachable bindings the compiler refused
   * solely for a zero-width argument in an unknown/surplus application
   * (void arity, ADR pending; e.g. {@code GHC.Internal.IO.Handle.Text.lvl14}
   * feeding {@code hGetContents'13}). These bodies were never lowered, so
   * no class entry exists; instead of refusing the whole program at link
   * time, each gets a synthesized fault entry (see
   * {@link #deferredFaultInfo}) that faults only if actually entered.
   * Programs that never enter them (withFile001 dies in openFile first)
   * link and run with native-observable behavior; entering one faults
   * loudly with the recorded refusal instead of silently miscomputing.
   * Key: binding key. Value: the synthesized FUNCTION fault info (CAF
   * fills wrap the THUNK twin from {@link #deferredFaultThunkInfo}).
   */
  private final Map<String, Info> deferredFaultInfos = new HashMap<>();
  private final Map<String, Info> deferredFaultThunkInfos = new HashMap<>();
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

  /**
   * Scoped exception-renderer root for this linked program (annot278 /
   * ffi008): the exact {@code GHC.Internal.Exception.Type.displayExceptionWithInfo}
   * binding when the jar manifest carries it, validated and reached like
   * the {@code flushStdHandles} second root (function, arity 1, lifted ->
   * lifted), plus its resolved same-session {@link Info} after
   * instantiation. Instance state only — never static/global — so two
   * linkers (two programs/sessions) can never observe each other's
   * renderer. Absent (pruned) bindings stay null and never refuse the
   * link; a present-but-corrupt binding refuses fail-closed during the
   * link. Reset by {@link #clearFastContext} at every link entry.
   */
  private Binding exceptionRendererBinding;

  /** Resolved renderer {@link Info} for this linker's session, or null. */
  private Info exceptionRendererInfo;

  /**
   * Snapshot of modules verified upfront (both modes verify every planned
   * module), by bare module name (legacy snapshot shape; simultaneous
   * same-name units collapse here — {@link #verifiedShardCount()} counts
   * the exact qualified identities).
   */
  public Set<String> verifiedShards() {
    Set<String> bare = new LinkedHashSet<>();
    for (String q : verifiedShards) {
      bare.add(moduleName(q));
    }
    return bare;
  }

  /**
   * Snapshot of modules defined so far, in define order, by bare module
   * name (legacy snapshot shape; {@link #definedShardCount()} counts the
   * exact qualified identities).
   */
  public Set<String> definedShards() {
    Set<String> bare = new LinkedHashSet<>();
    for (String q : definedShards) {
      bare.add(moduleName(q));
    }
    return bare;
  }

  /**
   * Snapshot of planned-but-not-yet-defined (cold, deferred) modules, by
   * bare module name (legacy snapshot shape; simultaneous same-name units
   * collapse here — internal consumers use {@link #deferredQualified()}).
   */
  public Set<String> deferredShards() {
    Set<String> deferred = new LinkedHashSet<>();
    for (String q : deferredQualified()) {
      deferred.add(moduleName(q));
    }
    return deferred;
  }

  /** Exact deferred set by qualified (unit, module) identity (internal consumers). */
  private Set<String> deferredQualified() {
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

  /** Test seam: cached shared-boot parent-byte entries (See Note [Cold-Start Shared-Boot Parent-Byte Reuse]). */
  int verifiedParentBytesForTests() {
    return verifiedParentBytes.size();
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
        throw refused("wired-image: cannot read ", WiredImage.ENTRY, ": ", e.getMessage());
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
   * Wave 35D: invert a manifest entry name to its qualified identity
   * ({@code hs/&lt;unit&gt;/&lt;Mod/Path&gt;.link.json} →
   * {@code Mod.Path \u0000 unit}, the unit segment decoded from its
   * {@link UnitPaths#encodeUnit} form), or null when the name does not
   * follow the compiler's layout (parsed eagerly at construction
   * instead). Two units carrying the same module invert to distinct
   * identities (see Note [Exact Unit-Module Link Identity]).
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
    return qmid(decodeUnitSegment(rest.substring(0, slash)), modPath.replace('/', '.'));
  }

  /** Inverse of {@link UnitPaths#encodeUnit} for one path segment (identity on dot-free units). */
  private static String decodeUnitSegment(String encoded) {
    StringBuilder sb = new StringBuilder(encoded.length());
    for (int i = 0; i < encoded.length(); i++) {
      char c = encoded.charAt(i);
      if (c == 'z' && i + 1 < encoded.length()) {
        char n = encoded.charAt(i + 1);
        if (n == 'z') {
          sb.append('z');
          i++;
          continue;
        }
        if (n == 'i') {
          sb.append('.');
          i++;
          continue;
        }
        if (n == 'x' && i + 3 < encoded.length()) {
          int hi = Character.digit(encoded.charAt(i + 2), 16);
          int lo = Character.digit(encoded.charAt(i + 3), 16);
          if (hi >= 0 && lo >= 0) {
            sb.append((char) ((hi << 4) | lo));
            i += 3;
            continue;
          }
        }
      }
      sb.append(c);
    }
    return sb.toString();
  }

  /** Decoded unit segment of a compiler-layout manifest entry name, or null for atypical names. */
  private static String unitForManifestPath(String name) {
    String q = moduleForManifestPath(name);
    return q == null ? null : unitName(q);
  }

  /** Qualified identity encoded in a module class prefix ({@code hs/&lt;unit&gt;/&lt;Mod/Path&gt;} prefixes). */
  private static String qmidForModulePrefix(String modulePrefix, String module) {
    int first = modulePrefix.indexOf('/');
    int second = first < 0 ? -1 : modulePrefix.indexOf('/', first + 1);
    if (!modulePrefix.startsWith("hs/") || second < 0) {
      return module;
    }
    return qmid(decodeUnitSegment(modulePrefix.substring(first + 1, second)), module);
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
      throw jsonRefused(name, ": cannot read manifest: ", e.getMessage());
    }
    ingestFetchedManifest(name, bytes);
  }

  /**
   * Ingest and index already-fetched manifest bytes under an entry name
   * the caller has recorded in {@link #fetchedManifests}. The wired fast
   * replay fetches raw bytes itself so it can check the wired manifest
   * digest BEFORE any JSON decoding (a tampered manifest then refuses
   * as {@link Loader.Rejected}, never as a parse error), then lands here.
   */
  private void ingestFetchedManifest(String name, byte[] bytes) throws Refused, Json.Refused {
    String module = ingestManifest(name, bytes);
    indexManifest(module);
    // Incremental OPT-14 lookup indexing for this module's bindings only
    // (the bulk buildLookupIndexes ran over the empty map at construction).
    // Scans the ingested manifest's binding list instead of all bindings,
    // so on-demand fetches scale with demanded modules, not the jar size.
    Map<String, Object> ingested = manifests.get(module);
    if (ingested != null) {
      for (Object b : Json.arr(ingested.get("bindings"), "bindings")) {
        Map<String, Object> bm = Json.obj(b, "binding");
        Object idRaw = bm.get("id");
        if (idRaw == null) {
          continue;
        }
        String bk;
        try {
          bk = key(idRaw);
        } catch (Refused refused) {
          continue;
        }
        Binding nb = bindings.get(bk);
        if (nb != null && nb.module().equals(module)) {
          indexBindingLookups(nb);
        }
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
    if (isQualified(module)) {
      List<String> candidates = manifestCandidates.get(module);
      if (candidates == null) {
        return false;
      }
      for (String name : candidates) {
        fetchManifest(name);
      }
      return manifests.containsKey(module);
    }
    // Bare request: fetch every unit's candidate for this module name so
    // callers can distinguish absent (false), unique, and ambiguous.
    boolean any = false;
    for (Map.Entry<String, List<String>> e : manifestCandidates.entrySet()) {
      if (!moduleName(e.getKey()).equals(module)) {
        continue;
      }
      for (String name : e.getValue()) {
        fetchManifest(name);
      }
      any = true;
    }
    if (!any) {
      return false;
    }
    for (String parsed : manifests.keySet()) {
      if (moduleName(parsed).equals(module)) {
        return true;
      }
    }
    return false;
  }

  /**
   * Resolve a bare module name to its unique qualified identity, refusing
   * when more than one unit carries the name (no ambiguous unqualified
   * picks, see Note [Exact Unit-Module Link Identity]). Already-qualified
   * identities pass through. Returns null when no unit carries the name.
   */
  private String resolveBareModule(String module) throws Refused, Json.Refused {
    if (isQualified(module)) {
      return module;
    }
    ensureManifestParsed(module);
    String found = null;
    for (String parsed : manifests.keySet()) {
      if (moduleName(parsed).equals(module)) {
        if (found != null && !found.equals(parsed)) {
          throw refused(
              "ambiguous module ", module, ": carried by units ", unitName(found), " and ", unitName(parsed),
              "; qualify the unit");
        }
        found = parsed;
      }
    }
    return found;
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
      parsed = Json.parseManifest(bytes);
    } catch (Json.Refused r) {
      throw jsonRefused(name, ": ", r.getMessage());
    }
    Map<String, Object> m = Json.obj(parsed, name);
    if (!"ghc-jvm-link".equals(m.get("format")) || !Integer.valueOf(3).equals(m.get("version"))) {
      throw refused(name, ": not a version 3 link manifest");
    }
    if (!Abi.RTS_ABI.equals(m.get("rts_abi"))) {
      throw refused(name, ": built for RTS ABI ", m.get("rts_abi"), ", this runtime is ", Abi.RTS_ABI);
    }
    String module = Json.str(m.get("module"), "module");
    String unit = Json.str(m.get("unit"), "unit");
    if (module.indexOf('\u0000') >= 0 || unit.indexOf('\u0000') >= 0) {
      throw refused(name, ": corrupt manifest identity for module ", module, " unit ", unit);
    }
    // Corrupt-layout refusal: a compiler-layout entry name encodes its
    // unit in the hs/<unit>/ segment; a manifest claiming another unit
    // for that path is a mismatched/tampered artefact, never a second
    // identity hiding under a known path.
    String pathUnit = unitForManifestPath(name);
    if (pathUnit != null && !pathUnit.equals(unit)) {
      throw refused(name, ": manifest unit ", unit, " does not match entry path unit ", pathUnit,
          " for module ", module);
    }
    if (m.get("class") instanceof String classField && classField.indexOf('\u0000') >= 0) {
      throw refused(name, ": corrupt manifest class identity for module ", module);
    }
    String qualified = qmid(unit, module);
    // FE-08 (exact): a second manifest for the same (unit, module)
    // silently overwrote the first. The same module from a different
    // unit is a distinct instantiation and ingests independently.
    if (manifests.containsKey(qualified)) {
      throw refused(name, ": duplicate manifest for module ", module, " of unit ", unit);
    }
    manifests.put(qualified, m);
    linkJsonByModule.put(qualified, bytes);
    manifestEntryByModule.put(qualified, name);
    return qualified;
  }

  /** Build the binding and constructor indexes from ingested manifests. */
  private void indexBindings() throws Refused, Json.Refused {
    for (Map.Entry<String, Map<String, Object>> e : manifests.entrySet()) {
      indexManifest(e.getKey());
    }
  }

  /**
   * Refuse NUL bytes in the structural identity fields of one binding,
   * constructor, or import id ({@code module}/{@code unit}/{@code entity}/
   * {@code ns}). Those fields join into NUL-separated registry and
   * qualified-identity keys, where an embedded NUL can shift a field
   * boundary and alias another identity. The {@code name} field is
   * deliberately exempt: rendered binding keys escape it injectively
   * (a NUL-bearing name stays a distinct binding, never an alias).
   */
  private static void requireCleanIdentityFields(String what, Map<String, Object> id)
      throws Refused {
    for (String field : List.of("module", "unit", "entity", "ns")) {
      Object value = id.get(field);
      if (value instanceof String s && s.indexOf('\u0000') >= 0) {
        throw refused(what, " identity field \"", field, "\" contains NUL: ", s);
      }
    }
  }

  /**
   * Wave 35D: index one ingested manifest's bindings and constructors
   * (shared by the eager full index and every on-demand fetch).
   */
  private void indexManifest(String module) throws Refused, Json.Refused {
    Map<String, Object> manifest = manifests.get(module);
    if (manifest.get("imports") instanceof List<?> importList) {
      for (Object imp : importList) {
        if (imp instanceof Map<?, ?>) {
          Object importId = Json.obj(imp, "import").get("id");
          if (importId instanceof Map<?, ?>) {
            requireCleanIdentityFields("import", Json.obj(importId, "id"));
          }
        }
      }
    }
    {
      // Identity components are loop-invariant: deriving them per binding
      // allocates a fresh substring for every row of a qualified module.
      String manifestModuleName = moduleName(module);
      String manifestUnitName = unitName(module);
      boolean anyForwarded = false;
      for (Object b : Json.arr(manifest.get("bindings"), "bindings")) {
        Map<String, Object> bm = Json.obj(b, "binding");
        Object idRaw = bm.get("id");
        // N3: missing id must be Refused, not IllegalArgumentException from Json.render(null).
        if (idRaw == null) {
          throw refused("binding in module ", module, " is missing id");
        }
        Map<String, Object> idObj = Json.obj(idRaw, "id");
        requireCleanIdentityFields("binding", idObj);
        String bk = key(idRaw);
        // Home declaration: the manifest module matches the binding
        // identity module. H0: GHC's root-main binder (:Main.main) is
        // inserted into the main module, so its identity module is :Main
        // while the manifest module is Main (or whatever -main-is
        // names). Same exception as validator V3.2.
        boolean home = (manifestModuleName.equals(idObj.get("module"))
            && (!(idObj.get("unit") instanceof String homeUnit) || manifestUnitName.equals(homeUnit)))
            || rootMain(manifest, idObj);
        anyForwarded |= validateForwardedBinding(bm, idRaw);
        Binding prior = bindings.get(bk);
        if (home) {
          if (prior != null && isHomeBinding(prior, idObj)) {
            // FE-08: duplicate binding entries silently overwrote.
            throw refused("duplicate binding ", pretty(idRaw));
          }
          if (prior != null) {
            // The true home declaration displaces an earlier fallback
            // copy (see Note [Per-Module Manifest Constant Copies]).
            retractBindingLookups(prior);
          }
          bindings.put(bk, new Binding(module, manifestUnitName, bm));
        } else if (prior == null) {
          // No declaration yet: a lone fallback copy links as-is (the
          // closed-world case whose defining module is never linked).
          bindings.put(bk, new Binding(module, manifestUnitName, bm));
        } else if (isHomeBinding(prior, idObj)) {
          // The home declaration wins; the fallback copy is dropped.
        } else if (prior.entry().equals(bm)) {
          // Exact-duplicate fallback copies collapse to the first, as in
          // the merge lane.
        } else {
          // N1: a conflicting foreign binding still refuses fail-closed.
          throw refused("binding ", pretty(idRaw), " is declared in module ", module
, " but names module ", idObj.get("module"));
        }
      }
      for (Object c : Json.arr(manifest.get("constructors"), "constructors")) {
        Map<String, Object> cm = Json.obj(c, "constructor");
        // D-182: a missing constructor id must be Refused, never
        // IllegalArgumentException from Json.render(null) — matching the
        // binding-id check above.
        Object constructorIdRaw = cm.get("id");
        if (constructorIdRaw == null) {
          throw refused("constructor in module ", module, " is missing id");
        }
        requireCleanIdentityFields("constructor", Json.obj(constructorIdRaw, "id"));
        String k = key(constructorIdRaw);
        List<Object> reps = Json.arr(cm.get("field_reps"), "field_reps");
        int tag = Json.num(cm.get("tag"), "tag");
        Info prior = constructors.get(k);
        if (prior != null && (prior.tag != tag || !constructorReps.get(k).equals(reps))) {
          throw refused("constructor ", pretty(cm.get("id")), " is described two different ways");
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
          // Wave 35D v2: retain the IPE provenance triple for the fast-plan
          // emitter (the Info keeps only an opaque lazy supplier).
          constructorIpeByKey.put(k, ipeTriple(cm));
        }
      }
      // Only a completed walk publishes the fact: a refusal above leaves
      // the module unrecorded, so forwardedExpected keeps its scan.
      forwardedKnown.put(module, anyForwarded);
    }
  }

  /**
   * Strict ingest validation of the optional {@code "forwarded":true} link
   * metadata marker, mirrored from the producer binding contract. A row
   * carrying the key is a forwarded function definition whose result
   * convention is deliberately absent: it must be a {@code function} (never
   * an import — imports never carry the key), the value must be Boolean
   * {@code true}, {@code label} an int {@code >= 0}, {@code arity} a
   * positive int at least the physical {@code arg_reps} length (an array of
   * valid physical ABI representation strings, per {@link #repCode}), and
   * {@code result_reps} key-absent (a present key refuses, including a
   * present {@code null} from a caller-built map — never a guessed result
   * convention). {@code dead_end}, {@code bytes} and {@code refusal} keys
   * must likewise be absent. Runs for every row before duplicate/fallback
   * resolution, so a hostile duplicate copy refuses instead of being
   * silently dropped. Rows without the key are legacy rows and keep their
   * exact previous handling. Returns whether the row carries the marker
   * (a present key that survived validation is necessarily
   * {@code Boolean.TRUE}), so the caller can record the fact without a
   * second row lookup.
   */
  private static boolean validateForwardedBinding(Map<String, Object> bm, Object idRaw) throws Refused {
    if (!bm.containsKey("forwarded")) {
      return false;
    }
    String who = pretty(idRaw);
    if (!Boolean.TRUE.equals(bm.get("forwarded"))) {
      throw refused("binding ", who, ": \"forwarded\" must be Boolean true");
    }
    if (!"function".equals(bm.get("kind"))) {
      throw refused("binding ", who, ": \"forwarded\" is only permitted on a \"function\" binding");
    }
    if (!(bm.get("label") instanceof Integer label) || label < 0) {
      throw refused("binding ", who, ": \"forwarded\" requires an integer \"label\" >= 0");
    }
    if (!(bm.get("arity") instanceof Integer arity) || arity < 1) {
      throw refused("binding ", who, ": \"forwarded\" requires a positive integer \"arity\"");
    }
    if (!(bm.get("arg_reps") instanceof List<?> reps)) {
      throw refused("binding ", who, ": \"forwarded\" requires \"arg_reps\" to be an array of physical representations");
    }
    for (Object rep : reps) {
      if (!(rep instanceof String repName)) {
        throw refused("binding ", who, ": \"forwarded\" requires \"arg_reps\" entries to be physical representation strings");
      }
      try {
        repCode(repName);
      } catch (Refused bad) {
        throw refused("binding ", who, ": \"forwarded\" requires valid physical \"arg_reps\", got \"", repName, "\"");
      }
    }
    if (arity < reps.size()) {
      throw refused("binding ", who, ": \"forwarded\" requires \"arity\" >= \"arg_reps\" length");
    }
    if (bm.containsKey("result_reps")) {
      throw refused("binding ", who, ": \"forwarded\" forbids \"result_reps\" (absent result convention, never guessed)");
    }
    if (bm.containsKey("dead_end") || bm.containsKey("bytes") || bm.containsKey("refusal")) {
      throw refused("binding ", who, ": \"forwarded\" forbids \"dead_end\", \"bytes\" and \"refusal\"");
    }
    return true;
  }

  /*
   * Note [Checked Forwarding Evidence]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The producer emits exactly one class-level {@code GhcForwarders}
   * attribute on a module class iff that module's manifest declares any
   * binding with {@code "forwarded":true}. The payload is the SHA-256
   * digest of the entire paired manifest. Bytecode calls through ordered
   * import slots. Checking only the marked rows would allow redirecting
   * those slots without invalidating evidence. We force an exact match
   * against the {@link UnknownAttribute} contents read through the JDK 25
   * ClassFile API ({@code ClassFile.parse(...).attributes()}) from the
   * exact class bytes that already passed the wired-digest checks (when
   * wired) and {@link Loader#check}: no duplicate attribute, no missing
   * attribute, no stray attribute on an unmarked module, and never a
   * substring scan of arbitrary class bytes. Unmarked modules with no
   * attribute keep legacy handling byte-identically (including the
   * missing-class refusals, which still fire in the loader before this
   * check). The check runs only where {@link #verifyClassBytes} runs --
   * the validating normal and lazy paths, and only on modules the link
   * actually plans, so lazily undemanded classes are never looked up.
   * The wired fast-plan replay ingests each non-shared row's manifest
   * through the validating ingest in {@code verifyFastRows} (after the
   * replay-epoch gate), so this check runs there too; shared-boot rows
   * covered by the Leyden digest table are pinned by epoch plus those
   * digests instead. If the ClassFile API cannot read the attribute of a
   * marked module's verified bytes, the refusal names that exact
   * blocker; there is no fallback byte parser.
   */

  /**
   * The single positive witness for a marked module: SHA-256 of its
   * paired manifest bytes, refusing deterministically when those bytes
   * are missing. Both the recorded-fact path and the scan fallback in
   * {@link #forwardedExpected} obtain the digest here, so the two paths
   * cannot diverge in digest value, refusal message, or cache state
   * (a refusal throws before anything is cached).
   */
  private byte[] forwardedDigest(String module) throws Refused {
    byte[] bytes = linkJsonByModule.get(module);
    if (bytes == null) {
      throw refused(module, ": missing manifest bytes for GhcForwarders");
    }
    return WiredImage.sha256(bytes);
  }

  /**
   * Expected {@code GhcForwarders} payload bytes for {@code module}, or
   * null when the module declares no marked definition (or its manifest
   * has not been ingested on this path — a shared-boot trusted row of
   * the wired fast-plan replay, covered by epoch plus digests above).
   */
  private byte[] forwardedExpected(String module) throws Refused, Json.Refused {
    if (forwardedPayloads.containsKey(module)) {
      return forwardedPayloads.get(module);
    }
    // Indexed modules recorded their forwarded fact during the binding
    // walk indexManifest already performs; answer from it instead of
    // re-scanning every binding row. Unindexed modules fall through to
    // the original scan, so every existing path keeps its result.
    boolean marked = false;
    Boolean knownForwarded = forwardedKnown.get(module);
    if (knownForwarded != null) {
      marked = knownForwarded;
    } else {
      Map<String, Object> manifest = manifests.get(module);
      if (manifest == null) {
        // Cache only from an ingested manifest: an absent manifest (wired
        // fast-plan replay) must not poison a later validating link on this
        // same instance once the manifest is parsed.
        return null;
      }
      for (Object b : Json.arr(manifest.get("bindings"), "bindings")) {
        if (Boolean.TRUE.equals(Json.obj(b, "binding").get("forwarded"))) {
          marked = true;
          break;
        }
      }
    }
    byte[] expected = marked ? forwardedDigest(module) : null;
    forwardedPayloads.put(module, expected);
    return expected;
  }

  /**
   * Force the exact {@code GhcForwarders} contract between {@code module}'s
   * manifest and the class-level attributes of its already-verified class
   * {@code bytes}: exactly one attribute with the expected payload iff the
   * manifest marks any definition, none otherwise.
   */
  private void checkForwardedAttribute(String module, String internalName, byte[] bytes)
      throws Refused, Json.Refused {
    if (!manifests.containsKey(module)) {
      // Shared-boot trusted row on the wired fast-plan replay: the replay
      // epoch plus the authenticated image digests pin these exact bytes
      // to the emission of a validating link that ran this check. Every
      // other fast-plan row has its manifest ingested by verifyFastRows
      // before verifyClassBytes, so it reaches the check below.
      return;
    }
    byte[] expected = forwardedExpected(module);
    int found = 0;
    byte[] actual = null;
    try {
      ClassModel model = ClassFile.of().parse(bytes);
      for (Attribute<?> attr : model.attributes()) {
        if (attr instanceof UnknownAttribute ua
            && "GhcForwarders".equals(ua.attributeName().stringValue())) {
          found++;
          actual = ua.contents();
        }
      }
    } catch (RuntimeException e) {
      throw refused(module, ": GhcForwarders attribute unavailable on class ", internalName,
          ": ", e.getMessage());
    }
    if (expected == null) {
      if (found > 0) {
        throw refused(module, ": class ", internalName,
            " carries GhcForwarders but its manifest declares no forwarded binding");
      }
      return;
    }
    if (found == 0) {
      throw refused(module, ": class ", internalName,
          " is missing GhcForwarders for its forwarded definitions");
    }
    if (found > 1) {
      throw refused(module, ": class ", internalName, " carries duplicate GhcForwarders attributes");
    }
    if (!java.security.MessageDigest.isEqual(expected, actual)) {
      throw refused(module, ": GhcForwarders payload mismatch for class ", internalName);
    }
  }

  /*
   * Note [Per-Module Manifest Constant Copies]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The frontend materializes closed external manifest constants as
   * synthesized home bindings carrying the external's own global
   * identity (See Note [External Manifest Constants] in
   * {@code StgToMstg}; the merge lane keeps one copy of each
   * exact-duplicate binding, See Note [Merge Drops Exact-Duplicate
   * Bindings]). The per-module link manifests therefore declare
   * bindings whose identity module differs from the declaring
   * manifest: a fallback copy, not a misattribution. Resolution is
   * order-independent: a home declaration always wins and displaces
   * fallback copies; exact-duplicate fallback copies collapse to the
   * first; a lone fallback copy links as-is (its defining module is
   * never linked); anything else — a conflicting copy, a second home
   * declaration — refuses fail-closed exactly as before (N1/FE-08).
   * Dropping a redundant copy is tamper-safe: the surviving entry is
   * always byte-identical to the dropped one or the true home
   * declaration, so no link can resolve a use to attacker bytes that
   * the kept entry does not already carry.
   */

  /**
   * True when a recorded binding is the authoritative home declaration
   * for an identity: its declaring manifest module matches the
   * identity module, or it was kept under the root-main (H0)
   * exception (see Note [Per-Module Manifest Constant Copies]).
   */
  private boolean isHomeBinding(Binding b, Map<String, Object> idObj) throws Json.Refused {
    if (moduleName(b.module()).equals(idObj.get("module"))
        && (!(idObj.get("unit") instanceof String idUnit) || unitName(b.module()).equals(idUnit))) {
      return true;
    }
    Map<String, Object> pm = manifests.get(b.module());
    if (pm == null) {
      return false;
    }
    Object pidRaw = b.entry().get("id");
    if (pidRaw == null) {
      return false;
    }
    return rootMain(pm, Json.obj(pidRaw, "id"));
  }

  /**
   * Withdraw the lookup-index entries of a fallback copy displaced by
   * its home declaration (see Note [Per-Module Manifest Constant
   * Copies]). The entry index never holds fallback copies (it keys
   * identity-module declarations only), so only the root index and the
   * fstable export list can reference the copy.
   */
  private void retractBindingLookups(Binding prior) {
    try {
      Map<String, Object> pid = Json.obj(prior.entry().get("id"), "id");
      Object modObj = pid.get("module");
      Object nameObj = pid.get("name");
      Object entObj = pid.get("entity");
      Object unitObj = pid.get("unit");
      Object nsObj = pid.get("ns");
      if (!pid.containsKey("ord")
          && modObj instanceof String idMod
          && nameObj instanceof String idName
          && entObj instanceof String ent
          && unitObj instanceof String unit
          && nsObj instanceof String ns) {
        rootIndex.remove(new RootKey(prior.module(), ent, unit, idMod, idName, ns), prior);
      }
    } catch (Json.Refused ignored) {
      // Unparseable ids are never indexed; nothing to retract.
    }
    fstableExports.removeIf(b -> b == prior);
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
        if (moduleName(b.module()).equals(idMod)
            && (!(id.get("unit") instanceof String idUnit) || unitName(b.module()).equals(idUnit))) {
          EntryKey ek = new EntryKey(unitName(b.module()), idMod, idName);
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

  /**
   * Find the exported binding {@code module.name} (no ord) in exactly one
   * unit, or null when absent. When several units export the same name
   * the bare lookup refuses ambiguous (no unqualified picks); callers
   * that know the unit use {@link #findEntry(String, String, String)}.
   */
  private Binding findEntry(String module, String name) throws Refused, Json.Refused {
    // Wave 35D: every unit's manifest for this module parses on demand
    // (no-op when already parsed); unreachable modules stay untouched.
    ensureManifestParsed(module);
    Binding found = null;
    Set<String> units = new HashSet<>();
    for (EntryKey ek : entryIndex.keySet()) {
      if (ek.module().equals(module) && ek.name().equals(name)) {
        units.add(ek.unit());
      }
    }
    for (EntryKey ek : ambiguousEntries) {
      if (ek.module().equals(module) && ek.name().equals(name)) {
        units.add(ek.unit());
      }
    }
    if (units.size() > 1) {
      throw refused("ambiguous entry ", module, ".", name,
          ": exported by units ", units, "; qualify the unit");
    }
    if (units.size() == 1) {
      return findEntry(units.iterator().next(), module, name);
    }
    // Legacy scan fallback for unindexable shapes (still exact: a second
    // match in any unit refuses instead of picking one).
    for (Map.Entry<String, Binding> e : bindings.entrySet()) {
      Map<String, Object> id = Json.obj(e.getValue().entry().get("id"), "id");
      // Identity module, not only the manifest module. A Hello document holds
      // both Main.main and :Main.main; the launcher asks for Main.main.
      if (moduleName(e.getValue().module()).equals(module)
          && module.equals(id.get("module"))
          && name.equals(id.get("name"))
          && !id.containsKey("ord")) {
        if (found != null && found != e.getValue()) {
          throw refused("ambiguous entry ", module, ".", name);
        }
        found = e.getValue();
      }
    }
    return found;
  }

  /**
   * Find the exported binding {@code unit.module.name} (no ord) from the
   * exact unit, or null when that unit does not export it. An absent unit
   * never falls back to another unit's same-named binding.
   */
  private Binding findEntry(String unit, String module, String name) throws Refused, Json.Refused {
    String qualified = qmid(unit, module);
    ensureManifestParsed(qualified);
    EntryKey ek = new EntryKey(unit, module, name);
    if (ambiguousEntries.contains(ek)) {
      throw refused("ambiguous entry ", module, ".", name, " in unit ", unit);
    }
    Binding indexed = entryIndex.get(ek);
    if (indexed != null) {
      return indexed;
    }
    Binding entry = null;
    for (Map.Entry<String, Binding> e : bindings.entrySet()) {
      Map<String, Object> id = Json.obj(e.getValue().entry().get("id"), "id");
      if (e.getValue().module().equals(qualified)
          && module.equals(id.get("module"))
          && unit.equals(String.valueOf(id.get("unit")))
          && name.equals(id.get("name"))
          && !id.containsKey("ord")) {
        if (entry != null && entry != e.getValue()) {
          throw refused("ambiguous entry ", module, ".", name, " in unit ", unit);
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
      if (isQualified(declaringModule)) {
        // The declaring manifest's own unit must be the root identity's
        // unit: a same-named module of another unit carrying a fallback
        // copy of the root never substitutes for the home declaration.
        if (unitName(declaringModule).equals(rUnit)) {
          Binding indexed =
              rootIndex.get(new RootKey(declaringModule, rEnt, rUnit, rMod, rName, rNs));
          if (indexed != null) {
            return indexed;
          }
        }
      } else {
        // Bare declaring name: probe only the root identity's own unit
        // (rUnit) carrying it, so simultaneous same-name units never
        // cross-match and a fallback copy in another unit's manifest of
        // the same module name can never supply the root.
        for (String parsed : manifests.keySet()) {
          if (moduleName(parsed).equals(declaringModule) && unitName(parsed).equals(rUnit)) {
            Binding indexed =
                rootIndex.get(new RootKey(parsed, rEnt, rUnit, rMod, rName, rNs));
            if (indexed != null) {
              return indexed;
            }
          }
        }
      }
    }
    for (Map.Entry<String, Binding> e : bindings.entrySet()) {
      if (isQualified(declaringModule)) {
        if (!e.getValue().module().equals(declaringModule)) {
          continue;
        }
      } else if (!moduleName(e.getValue().module()).equals(declaringModule)) {
        continue;
      }
      Map<String, Object> id = Json.obj(e.getValue().entry().get("id"), "id");
      if (id.containsKey("ord") || rootId.containsKey("ord")) {
        continue;
      }
      // Owner unit: a qualified declaring manifest of a different unit
      // than the identity's own unit is a fallback copy, never the root
      // (bare legacy identities carry no qualified unit and keep the
      // legacy scan behaviour below).
      String ownerUnit = unitName(e.getValue().module());
      if (id.get("unit") instanceof String idUnit && !ownerUnit.isEmpty()
          && !ownerUnit.equals(idUnit)) {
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
      throw refused("entry ", module, ".", name, " is not a function");
    }
    if (Json.num(e.get("arity"), "arity") != arity || !Json.arr(e.get("arg_reps"), "arg_reps").equals(List.copyOf(argReps))) {
      throw refused("entry ", module, ".", name, " must take ", arity, " argument(s) of ", argReps, ", it takes ", e.get("arg_reps"));
    }
    Object result = e.get("result_reps");
    if (result == null || !Json.arr(result, "result_reps").equals(List.copyOf(resultReps))) {
      throw refused("entry ", module, ".", name, " must return ", resultReps, ", it returns "
, (result == null ? "an unrecorded representation" : result));
    }
  }

  /** Wave 35D v2: drop any recorded {@code linkRoot} context (a later {@link #emitWiredImage} then renders plan-less v2 rows). */
  private void clearFastContext() {
    fastRootDeclaringModule = null;
    fastRootIdKey = null;
    fastRootIsCaf = false;
    fastEntryArity = 0;
    fastEntryArgReps = List.of();
    fastEntryResultReps = List.of();
    fastEntryModule = null;
    fastEntryLabel = 0;
    fastEntryKey = null;
    fastSecondModule = null;
    fastSecondLabel = -1;
    fastExtras = List.of();
    fastPlanActive = false;
    fastDirects = List.of();
    fastTable = List.of();
    fastIndexOf.clear();
    fastSccOf = new int[0];
    fastPlans = new Plan[0];
    fastCode = new Code[0];
    fastImportTables = new Info[0][];
    fastEager = new boolean[0];
    fastImportShapes.clear();
    fastImportDepIdx = new int[0][];
    fastSccMembers.clear();
    fastStaticUseHomes = new int[0][];
    fastFilled = new boolean[0];
    currentWaveBits = null;
    lazyImportProxies.clear();
    fastCommitted = false;
    inLinkWave = false;
    exceptionRendererBinding = null;
    exceptionRendererInfo = null;
  }

  /**
   * Link the program whose entry is {@code module.name} and return the entry Info.
   * The bare module name resolves only when exactly one unit exports the
   * entry; simultaneous same-name units refuse ambiguous — use
   * {@link #link(String, String, String, String, int, List, List)}.
   */
  public Info link(String module, String name, int arity, List<String> argReps, List<String> resultReps)
      throws Refused, Loader.Rejected, Json.Refused {
    Binding entry = findEntry(module, name);
    if (entry == null) {
      throw refused("no exported binding ", module, ".", name);
    }
    return linkResolved(entry, module, name, arity, argReps, resultReps);
  }

  /**
   * Link the program whose entry is {@code unit.module.name} from the exact
   * unit (explicit disambiguation for simultaneous same-name modules, see
   * Note [Exact Unit-Module Link Identity]) and return the entry Info.
   * An entry absent from that unit is absent, never another unit's binding.
   */
  public Info link(String unit, String module, String name, int arity, List<String> argReps, List<String> resultReps)
      throws Refused, Loader.Rejected, Json.Refused {
    Binding entry = findEntry(unit, module, name);
    if (entry == null) {
      throw refused("no exported binding ", unit, ".", module, ".", name);
    }
    return linkResolved(entry, module, name, arity, argReps, resultReps);
  }

  /** Shared body of the bare and explicit-unit {@link #link} forms: the entry binding is already exactly resolved. */
  private Info linkResolved(Binding entry, String module, String name, int arity, List<String> argReps, List<String> resultReps)
      throws Refused, Loader.Rejected, Json.Refused {
    clearFastContext();
    String entryKey = key(entry.entry().get("id"));
    reach(entryKey);
    checkEntryShape(entry, module, name, arity, argReps, resultReps);
    // Scoped exception-renderer root (see Note [Scoped Exception Renderer
    // Root]): present bindings join this plan/session; absence skips.
    List<String> starts = new ArrayList<>(List.of(entry.module()));
    Binding renderer = reachExceptionRenderer(starts, null);
    Map<String, Object> e = entry.entry();
    planStarts(starts);
    // W15-4: scope the eager set after planning (no-op when lazy is off).
    if (renderer == null) {
      beginLazyScope(List.of(entry.module()));
    } else {
      beginLazyScope(List.of(entry.module(), renderer.module()));
    }
    // W15-FIX3: drop any prior linker's demand hooks before opening
    // this link's CAF stage (mirrors the per-new-link foreign-export
    // reset), so initial export registration cannot re-enter a stale hook.
    clearAllDemandHooks();
    Code entryCode;
    CafRegistry.beginLinkStage();
    try {
      entryCode = instance(entry.module());
      fillCafs();
      CafRegistry.commitLinkStage();
    } catch (Throwable t) {
      CafRegistry.abortLinkStageIfActive();
      throw t;
    }
    checkFormalArity();
    // W15-FIX3: arm only after commit (plus validation) completes.
    armDemandHookIfDeferred();
    resolveExceptionRenderer();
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
    {"GHC.Internal.Control.Exception.Base", "nestedAtomically"},
    {"GHC.Internal.Control.Exception.Base", "noMatchingContinuationPrompt"},
    {"GHC.Internal.IO.Exception", "cannotCompactFunction"},
  };

  private List<Binding> reachExtraExceptionRoots(List<String> startModules)
      throws Refused, Json.Refused {
    // See Note [RTS exception placeholders resolve independently of the
    // FFI gate] in CatchFrame: the exception CAFs above are core RTS
    // semantics (blackhole <<loop>>, deadlock detection, arithmetic), not
    // user-FFI artifacts, so they are reached (and later registered) even
    // when user FFI is refused. findEntry parses each module manifest on
    // demand, so pure programs pay one small lookup per exception root.
    // Absent bindings (pruned images) stay skipped, exactly as before.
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
    if (!Boolean.getBoolean("ghcjvm.allowUserFfi")) {
      return found;
    }
    // Wave 35D: bound the foreign-export discovery universe before
    // scanning. Wired jars parse exactly the build-time reachable set;
    // unwired jars keep the legacy full parse (same refusal universe).
    if (wired != null) {
      ensureWiredModulesParsed();
    } else {
      ensureAllManifestsParsed();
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

  /**
   * Note [Scoped Exception Renderer Root]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The pinned pure wrapper {@code GHC.Internal.Exception.Type.displayExceptionWithInfo
   * :: SomeException -> String} renders type, message, and non-empty context;
   * the arity-3 worker is never called directly. Programs that only raise
   * (ffi008: {@code error}/{@code pushCallStack}) never reference it, so
   * pruning drops it unless the linker roots it explicitly — exactly like
   * {@code flushStdHandles} in {@link #linkRoot} and the exception CAFs in
   * {@link #reachExtraExceptionRoots}: {@link #findEntry} + {@link
   * #checkEntryShape} (function, arity 1, {@code [lifted] -> [lifted]}) +
   * {@link #reach}, all inside this linker's session. Absence (pruned
   * image, {@code findEntry} null) is not an error: the caller falls back
   * to the legacy top-handler report. A present-but-corrupt binding
   * (wrong kind/shape, refused or missing dependencies reached through
   * it) refuses the link fail-closed, like a corrupt second root.
   * Rooting into {@code starts} plans the renderer's module in the same
   * plan/instantiate/fill pass; rooting into {@code extras} (root paths
   * only) also records it in the existing extras encoding so the wired
   * fast plan replays it with no new metadata field. Registration of the
   * extra itself stays a no-op (only {@code $fstableZC*} names publish).
   */
  private static final String EXCEPTION_RENDERER_MODULE = "GHC.Internal.Exception.Type";

  private static final String EXCEPTION_RENDERER_NAME = "displayExceptionWithInfo";

  private Binding reachExceptionRenderer(List<String> starts, List<Binding> extras)
      throws Refused, Json.Refused {
    Binding b = findEntry(EXCEPTION_RENDERER_MODULE, EXCEPTION_RENDERER_NAME);
    if (b == null) {
      return null;
    }
    checkEntryShape(b, EXCEPTION_RENDERER_MODULE, EXCEPTION_RENDERER_NAME, 1,
        List.of("lifted"), List.of("lifted"));
    reach(key(b.entry().get("id")));
    if (!starts.contains(b.module())) {
      starts.add(b.module());
    }
    exceptionRendererBinding = b;
    if (extras != null) {
      extras.add(b);
    }
    return b;
  }

  /**
   * Resolve the rooted renderer's same-session {@link Info} after
   * instantiation (the {@code flushStdHandles} second-root resolution,
   * plus kind/formal-arity validation). Absent stays null. A validating
   * link whose renderer module is still deferred in lazy mode stays null
   * here and resolves on demand through {@link #exceptionRenderer()};
   * any other missing instance is a corrupt present root and refuses.
   * The wired fast path carries no manifest {@link Binding}: the
   * renderer rides the existing extras encoding, scanned here.
   */
  private void resolveExceptionRenderer() throws Refused, Json.Refused {
    Binding b = exceptionRendererBinding;
    if (b == null) {
      resolveFastExceptionRenderer();
      return;
    }
    Code code = instances.get(b.module());
    if (code == null) {
      if (lazyEager != null && deferredQualified().contains(b.module())) {
        exceptionRendererInfo = null;
        return;
      }
      throw refused("exception renderer module ", b.module(), " not instantiated");
    }
    resolveRendererInfo(code, Json.num(b.entry().get("label"), "label"));
  }

  /** Fast-plan renderer scan over the recorded extras (see Note [Scoped Exception Renderer Root]). */
  private void resolveFastExceptionRenderer() throws Refused {
    if (!fastPlanActive) {
      exceptionRendererInfo = null;
      return;
    }
    for (FastExtraLink e : fastExtras) {
      if (EXCEPTION_RENDERER_MODULE.equals(moduleName(e.module()))
          && EXCEPTION_RENDERER_NAME.equals(e.name())
          && "function".equals(e.kind())) {
        Code code = instances.get(e.module());
        if (code == null) {
          exceptionRendererInfo = null;
          return;
        }
        resolveRendererInfo(code, e.label());
        return;
      }
    }
    exceptionRendererInfo = null;
  }

  private void resolveRendererInfo(Code code, int label) throws Refused {
    Info info;
    try {
      info = code.info(label);
    } catch (RuntimeException e) {
      throw refused("exception renderer ", EXCEPTION_RENDERER_MODULE, ".",
          EXCEPTION_RENDERER_NAME, " has no Info at label ", label);
    }
    if (info == null) {
      throw refused("exception renderer ", EXCEPTION_RENDERER_MODULE, ".",
          EXCEPTION_RENDERER_NAME, " has no Info at label ", label);
    }
    if (info.kind != Abi.FUNCTION) {
      throw refused("exception renderer ", EXCEPTION_RENDERER_MODULE, ".",
          EXCEPTION_RENDERER_NAME, " is not a FUNCTION info");
    }
    if (info.formalArity != 1) {
      throw refused("exception renderer ", EXCEPTION_RENDERER_MODULE, ".",
          EXCEPTION_RENDERER_NAME, " has formal arity ", info.formalArity,
          " but manifest arity 1");
    }
    // Physical lanes must agree with the [lifted] manifest shape, not
    // just the formal count: one reference argument, no word argument.
    if (info.wordArgs != 0 || info.refArgs != 1) {
      throw refused("exception renderer ", EXCEPTION_RENDERER_MODULE, ".",
          EXCEPTION_RENDERER_NAME, " has lane counts word=", info.wordArgs,
          ",ref=", info.refArgs, " but requires word=0,ref=1");
    }
    exceptionRendererInfo = info;
  }

  /** Whether the wired fast plan recorded the renderer extra for this link. */
  private boolean fastRendererExtraPresent() {
    if (!fastPlanActive) {
      return false;
    }
    for (FastExtraLink e : fastExtras) {
      if (EXCEPTION_RENDERER_MODULE.equals(moduleName(e.module()))
          && EXCEPTION_RENDERER_NAME.equals(e.name())
          && "function".equals(e.kind())) {
        return true;
      }
    }
    return false;
  }

  /**
   * The scoped exception renderer for this linked program, or null when
   * the renderer binding is absent (pruned), this linker has not linked
   * yet, or its module is not materialized and cannot be demand-
   * materialized. Package-private: same-package RTS code reaches it
   * through {@code Scheduler.programLinker().exceptionRenderer()} — there
   * is no static/global renderer. A deferred lazy owner demand-
   * materializes these shards (outside any link wave) and then resolves
   * from this linker's own instances; every failure fails closed to
   * null (the legacy top-handler report), never to another program's
   * renderer.
   */
  Info exceptionRenderer() {
    if (exceptionRendererInfo != null) {
      return exceptionRendererInfo;
    }
    boolean present = exceptionRendererBinding != null || fastRendererExtraPresent();
    if (!present) {
      return null;
    }
    String owner = exceptionRendererBinding != null
        ? exceptionRendererBinding.module()
        : EXCEPTION_RENDERER_MODULE;
    if (!instances.containsKey(owner)) {
      if (inLinkWave || deferredShards().isEmpty()) {
        return null;
      }
      try {
        materializeAuxiliary();
      } catch (Refused | Loader.Rejected | Json.Refused | RuntimeException e) {
        return null;
      }
    }
    if (!instances.containsKey(owner)) {
      return null;
    }
    try {
      resolveExceptionRenderer();
    } catch (Refused | Json.Refused | RuntimeException e) {
      return null;
    }
    return exceptionRendererInfo;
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
        throw refused("foreign export module ", b.module(), " not instantiated");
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
        throw refused("foreign export module ", b.module(), " not instantiated");
      }
      Info info;
      try {
        info = code.info(label);
      } catch (RuntimeException e) {
        throw refused("foreign export ", nm, " has no Info at label ", label);
      }
      if (info == null) {
        throw refused("foreign export ", nm, " has no Info at label ", label);
      }
      staged.put(nm, info);
    }
  }

  /**
   * Wave 35D v2: register one plan-carried auxiliary extra root. Mirrors
   * {@link #registerOneExtra} exactly (same CAF cells, same foreign-export
   * publication, same stashing contract), but resolves from the recorded
   * key, label, kind, and name instead of a parsed manifest map.
   */
  private void registerOneFastExtra(FastExtraLink e) throws Refused, Loader.Rejected, Json.Refused {
    if ("caf".equals(e.kind())) {
      Object cell = cafCell("rts extra root " + e.module(), e.module(), e.key(), e.label());
      if (e.name().startsWith("$fstableZC")) {
        MallocOps.registerForeignExport(e.name(), cell);
      }
    } else if ("function".equals(e.kind()) && e.name().startsWith("$fstableZC")) {
      Code code = instances.get(e.module());
      if (code == null) {
        throw refused("foreign export module ", e.module(), " not instantiated");
      }
      MallocOps.registerForeignExport(e.name(), code.info(e.label()));
    }
  }

  /**
   * Wave 35D v2: stage one plan-carried extra without publishing to
   * {@code MallocOps}. Mirrors {@link #stageOneExtra} (same resolution,
   * same staging map); the caller publishes only after validation and
   * commit succeed.
   */
  private void stageOneFastExtra(FastExtraLink e, Map<String, Object> staged)
      throws Refused, Loader.Rejected, Json.Refused {
    if ("caf".equals(e.kind())) {
      Object cell = cafCell("rts extra root " + e.module(), e.module(), e.key(), e.label());
      if (e.name().startsWith("$fstableZC")) {
        staged.put(e.name(), cell);
      }
    } else if ("function".equals(e.kind()) && e.name().startsWith("$fstableZC")) {
      Code code = instances.get(e.module());
      if (code == null) {
        throw refused("foreign export module ", e.module(), " not instantiated");
      }
      Info info;
      try {
        info = code.info(e.label());
      } catch (RuntimeException ex) {
        throw refused("foreign export ", e.name(), " has no Info at label ", e.label());
      }
      if (info == null) {
        throw refused("foreign export ", e.name(), " has no Info at label ", e.label());
      }
      staged.put(e.name(), info);
    }
  }

  /** Wave 35D v2: whether a plan-carried extra would publish a foreign export. */
  private static boolean isForeignExportFastExtra(FastExtraLink e) {
    return ("function".equals(e.kind()) || "caf".equals(e.kind()))
        && e.name().startsWith("$fstableZC");
  }

  /**
   * Wave 35D v2: register plan-carried auxiliary extras. Mirrors {@link
   * #registerAuxExtras} (same eager/lazy split, same clear-once contract):
   * eager links register immediately; lazy links register materialized
   * owners now and stash the rest in {@link #pendingFastExtras}.
   */
  private void registerFastExtras(List<FastExtraLink> extras) throws Refused, Loader.Rejected, Json.Refused {
    if (lazyEager == null) {
      if (Boolean.getBoolean("ghcjvm.allowUserFfi")) {
        MallocOps.clearForeignExports();
      }
      for (FastExtraLink e : extras) {
        registerOneFastExtra(e);
      }
      return;
    }
    if (Boolean.getBoolean("ghcjvm.allowUserFfi")) {
      MallocOps.clearForeignExports();
    }
    for (FastExtraLink e : extras) {
      if (instances.containsKey(e.module())) {
        registerOneFastExtra(e);
      } else {
        pendingFastExtras.add(e);
      }
    }
  }

  /**
   * Wave 35D v2: verify and publish the recorded import directs. The
   * validating link already checked every manifest arity on these exact
   * bytes; this re-checks each recorded arity against the live {@link
   * Info} (fail-closed on any skew) and publishes into {@link
   * ImportBootstrap}, replacing the reachable-and-bindings scan.
   */
  private void publishWiredImportDirects() throws Refused {
    for (WiredImage.FastDirect d : fastDirects) {
      String owner;
      try {
        owner = wired.moduleAt(d.owner);
      } catch (Refused refused) {
        throw new Refused("wired-image: bad direct owner");
      }
      // Wave 33D: directs owned by still-deferred modules publish at
      // materialization time (the wave re-runs this pass, which is
      // idempotent). The initial fast link publishes only materialized
      // owners; their arity checks already ran here.
      Code code = fastPlanActive && !fastTable.isEmpty()
          ? (d.owner < 0 || d.owner >= fastCode.length ? null : fastCode[d.owner])
          : instances.get(d.owner >= 0 && d.owner < fastPlans.length && fastPlans[d.owner] != null
              ? qmidForModulePrefix(fastPlans[d.owner].modulePrefix(), owner)
              : owner);
      if (code == null) {
        if (fastPlanActive && !fastTable.isEmpty()) {
          continue;
        }
        throw refused(
            "import ", d.module, ".", d.name, " owner ", owner, " was never instantiated");
      }
      Info info;
      try {
        info = code.info(d.label);
      } catch (RuntimeException e) {
        throw refused("import ", d.module, ".", d.name, " has no Info at label ", d.label);
      }
      if (info == null) {
        throw refused("import ", d.module, ".", d.name, " has no Info at label ", d.label);
      }
      if (info.kind != Abi.FUNCTION) {
        throw refused("import ", d.module, ".", d.name, " is not a FUNCTION info");
      }
      if (info.formalArity != d.arity) {
        throw refused("import ", d.module, ".", d.name, " has formal arity "
, info.formalArity, " but manifest arity ", d.arity);
      }
      ImportBootstrap.register(d.unit, d.module, d.name, info);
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
    Set<String> deferred = deferredQualified();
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
    // Wave 35D v2: plan-carried stashed extras (never foreign in a fast
    // plan — a foreign-exporting link takes the v1 manifest path — but
    // checked for the same contract).
    for (FastExtraLink e : pendingFastExtras) {
      if (isForeignExportFastExtra(e)) {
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
   *
   * <p>Wave 33D: clear every demand-materialization hook this linker may
   * have armed (foreign-export, CAF-cell, and condy lookups). Link
   * entries call this before opening a stage so a stale hook from a
   * previous link can never re-enter.
   */
  private static void clearAllDemandHooks() {
    MallocOps.clearDemandMaterializer();
    CafBootstrap.clearDemandMaterializer();
    LinkerCondyBootstrap.clearDemandMaterializer();
    ImportBootstrap.clearDemandMaterializer();
  }

  /** Wave 33D: disarm every hook once nothing remains deferred. */
  private static void disarmAllDemandHooksIfSettled(Linker l) {
    try {
      if (l.deferredShards().isEmpty() && l.pendingAuxExtras.isEmpty()
          && l.pendingFastExtras.isEmpty()) {
        clearAllDemandHooks();
      }
    } catch (Throwable ignored) {
    }
  }

  private void armDemandHookIfDeferred() {
    // Wave 33D: the gate is the scope, not the flag. Eager links leave
    // lazyEager null and disarm; any link that deferred shards (flag
    // lazy-shards or the always-lazy fast link) arms while work remains.
    if (lazyEager == null
        || deferredShards().isEmpty() && pendingAuxExtras.isEmpty() && pendingFastExtras.isEmpty()) {
      clearAllDemandHooks();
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
        throw illegalStateCause(e, "REFUSED: ", e.getMessage());
      } finally {
        disarmAllDemandHooksIfSettled(l);
      }
    });
    // Wave 33D: a CAF-cell load that misses while cold shards are
    // deferred demand-materializes and retries; a settled universe is
    // a no-op and the miss refuses exactly as before. Wave 33E-P2: a
    // planned owner materializes only its own wave; the validating
    // path and unknown owners keep the old full-settle behavior.
    CafBootstrap.setDemandMaterializer(owner -> {
      Linker l = weak.get();
      if (l == null) {
        CafBootstrap.clearDemandMaterializer();
        return false;
      }
      try {
        if (l.deferredShards().isEmpty() && l.pendingAuxExtras.isEmpty()
            && l.pendingFastExtras.isEmpty()) {
          return false;
        }
        if (!l.fastPlanActive || !l.fastIndexOf.containsKey(owner)) {
          l.materializeAuxiliary();
        } else {
          l.materializeWave(owner);
        }
        return true;
      } catch (RuntimeException e) {
        throw e;
      } catch (Error e) {
        throw e;
      } catch (Exception e) {
        throw illegalStateCause(e, "REFUSED: ", e.getMessage());
      } finally {
        disarmAllDemandHooksIfSettled(l);
      }
    });
    // Wave 33D: same demand hook for settled-immutable condy misses
    // (Info entry and the module-singleton static-direct load). Wave
    // 33E-P2: planned owners materialize only their own wave.
    LinkerCondyBootstrap.setDemandMaterializer(owner -> {
      Linker l = weak.get();
      if (l == null) {
        LinkerCondyBootstrap.clearDemandMaterializer();
        return false;
      }
      try {
        if (l.deferredShards().isEmpty() && l.pendingAuxExtras.isEmpty()
            && l.pendingFastExtras.isEmpty()) {
          return false;
        }
        if (!l.fastPlanActive || !l.fastIndexOf.containsKey(owner)) {
          l.materializeAuxiliary();
        } else {
          l.materializeWave(owner);
        }
        return true;
      } catch (RuntimeException e) {
        throw e;
      } catch (Error e) {
        throw e;
      } catch (Exception e) {
        throw illegalStateCause(e, "REFUSED: ", e.getMessage());
      } finally {
        disarmAllDemandHooksIfSettled(l);
      }
    });
    // Wave 33E-P2 fix: same demand hook for cross-module $direct
    // misses (TopHandler's eager invokedynamic into a deferred wave,
    // e.g. GHC.Internal.Conc.Signal.setHandler1). The hook's owner
    // coordinate is the callee module; planned owners materialize
    // only their own wave, exactly like the CAF and condy legs above.
    ImportBootstrap.setDemandMaterializer(owner -> {
      Linker l = weak.get();
      if (l == null) {
        ImportBootstrap.clearDemandMaterializer();
        return false;
      }
      try {
        if (l.deferredShards().isEmpty() && l.pendingAuxExtras.isEmpty()
            && l.pendingFastExtras.isEmpty()) {
          return false;
        }
        if (!l.fastPlanActive || !l.fastIndexOf.containsKey(owner)) {
          l.materializeAuxiliary();
        } else {
          l.materializeWave(owner);
        }
        return true;
      } catch (RuntimeException e) {
        throw e;
      } catch (Error e) {
        throw e;
      } catch (Exception e) {
        throw illegalStateCause(e, "REFUSED: ", e.getMessage());
      } finally {
        disarmAllDemandHooksIfSettled(l);
      }
    });
  }

  public Info[] linkUnion(
      String module, String name, int arity, List<String> argReps, List<String> resultReps,
      String module2, String name2, int arity2, List<String> argReps2, List<String> resultReps2)
      throws Refused, Loader.Rejected, Json.Refused {
    clearFastContext();
    Binding entry = findEntry(module, name);
    if (entry == null) {
      throw refused("no exported binding ", module, ".", name);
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
    starts.add(entry.module());
    if (second != null) {
      starts.add(second.module());
    }
    List<Binding> extraExc = reachExtraExceptionRoots(starts);
    Binding renderer = reachExceptionRenderer(starts, extraExc);
    planStarts(starts);
    // W15-4: eager = entry closure plus the returned secondary root's
    // closure (no-op when lazy is off).
    List<String> seeds = new ArrayList<>(List.of(entry.module()));
    if (second != null) {
      seeds.add(second.module());
    }
    if (renderer != null && !seeds.contains(renderer.module())) {
      seeds.add(renderer.module());
    }
    beginLazyScope(seeds);
    // W15-FIX3: drop any prior linker's demand hooks before opening
    // this link's CAF stage (mirrors the per-new-link foreign-export
    // reset), so initial export registration cannot re-enter a stale hook.
    clearAllDemandHooks();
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
    resolveExceptionRenderer();
    Info first = entryCode.info(Json.num(e.get("label"), "label"));
    if (second == null) {
      return new Info[] {first, null};
    }
    Code code2 = instances.get(second.module());
    if (code2 == null) {
      throw refused("entry ", module2, ".", name2, " module not instantiated");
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
    starts.add(entry.module());
    if (second != null) {
      starts.add(second.module());
    }
    List<Binding> extraExc = reachExtraExceptionRoots(starts);
    Binding renderer = reachExceptionRenderer(starts, extraExc);
    planStarts(starts);
    // W15-4: eager = entry closure plus the returned secondary root's
    // closure (no-op when lazy is off).
    List<String> seeds = new ArrayList<>(List.of(entry.module()));
    if (second != null) {
      seeds.add(second.module());
    }
    if (renderer != null && !seeds.contains(renderer.module())) {
      seeds.add(renderer.module());
    }
    beginLazyScope(seeds);
    // W15-FIX3: drop any prior linker's demand hooks before opening
    // this link's CAF stage (mirrors the per-new-link foreign-export
    // reset), so initial export registration cannot re-enter a stale hook.
    clearAllDemandHooks();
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
    resolveExceptionRenderer();
    int label = Json.num(entry.entry().get("label"), "label");
    Object cell = cafCell(
        "program entry " + module + "." + name, entry.module(), entryKey, label);
    if (!(cell instanceof Thunk)) {
      throw refused("program entry ", module, ".", name
, " has a non-thunk registry resident: "
, cell.getClass().getName());
    }
    Info first = CafEntryOps.entry(
        cell, "program entry " + module + "." + name);
    if (second == null) {
      return new Info[] {first, null};
    }
    Code code2 = instances.get(second.module());
    if (code2 == null) {
      throw refused("entry ", module2, ".", name2, " module not instantiated");
    }
    return new Info[] {first, code2.info(Json.num(second.entry().get("label"), "label"))};
  }

  /**
   * Wave 35D v2: whether the wired fast plan covers this {@code linkRoot}
   * call. Every condition is checked against strings and integers only —
   * no manifest is parsed. A mismatch (different program, entry, or call
   * shape) falls through to the validating legacy path, which parses and
   * refuses exactly as before.
   */
  private boolean fastRootMatches(Map<String, Object> rootId, String declaringModule,
      int arity, List<String> argReps, List<String> resultReps) {
    if (wired == null || !wired.hasFastPlan() || wired.hasForeignExports()) {
      return false;
    }
    WiredImage.FastPlan plan = wired.fastPlan();
    if (plan == null || !plan.rootDeclaringModule.equals(declaringModule)
        || plan.entryArity != arity
        || !plan.entryArgReps.equals(argReps)
        || !plan.entryResultReps.equals(resultReps)) {
      return false;
    }
    String idKey;
    try {
      idKey = key(rootId);
    } catch (Refused refused) {
      return false;
    }
    return plan.rootIdKey.equals(idKey);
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
    if (fastRootMatches(rootId, declaringModule, arity, argReps, resultReps)) {
      return linkRootFast(rootId, declaringModule, arity, argReps, resultReps);
    }
    clearFastContext();
    Binding entry = findRoot(rootId, declaringModule);
    if (entry == null) {
      throw refused(
          "no exported root binding ", pretty(rootId), " declared in ", declaringModule);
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
    Binding renderer = reachExceptionRenderer(starts, extraExc);
    planStarts(starts);
    // W15-4: eager = entry closure plus the returned secondary root's
    // closure (no-op when lazy is off).
    List<String> seeds = new ArrayList<>(List.of(entry.module()));
    if (second != null) {
      seeds.add(second.module());
    }
    if (renderer != null && !seeds.contains(renderer.module())) {
      seeds.add(renderer.module());
    }
    beginLazyScope(seeds);
    // W15-FIX3: drop any prior linker's demand hooks before opening
    // this link's CAF stage (mirrors the per-new-link foreign-export
    // reset), so initial export registration cannot re-enter a stale hook.
    clearAllDemandHooks();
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
    resolveExceptionRenderer();
    // Wave 35D v2: the validating link succeeded; record its root context
    // so emitWiredImage can serialize the pre-computed fast plan.
    captureFastContext(rootId, declaringModule, entry, second, extraExc,
        arity, argReps, resultReps, false);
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
   * Wave 35D v2: record a successful validating {@code linkRoot} run's
   * root context for {@link #emitWiredImage}. All key strings are the
   * validating link's own rendered keys, so the cold fork rebuilds
   * identical registry cells, fills, and directs from digest-verified
   * bytes alone.
   */
  private void captureFastContext(Map<String, Object> rootId, String declaringModule,
      Binding entry, Binding second, List<Binding> extras,
      int arity, List<String> argReps, List<String> resultReps, boolean isCaf)
      throws Refused, Json.Refused {
    fastRootDeclaringModule = declaringModule;
    fastRootIdKey = key(rootId);
    fastRootIsCaf = isCaf;
    fastEntryArity = arity;
    fastEntryArgReps = List.copyOf(argReps);
    fastEntryResultReps = List.copyOf(resultReps);
    fastEntryModule = entry.module();
    fastEntryLabel = Json.num(entry.entry().get("label"), "label");
    fastEntryKey = key(entry.entry().get("id"));
    if (second == null) {
      fastSecondModule = null;
      fastSecondLabel = -1;
    } else {
      fastSecondModule = second.module();
      fastSecondLabel = Json.num(second.entry().get("label"), "label");
    }
    List<FastExtraLink> out = new ArrayList<>(extras.size());
    for (Binding b : extras) {
      Map<String, Object> id = Json.obj(b.entry().get("id"), "id");
      Object name = id.get("name");
      out.add(new FastExtraLink(b.module(),
          key(b.entry().get("id")), Json.num(b.entry().get("label"), "label"),
          String.valueOf(b.entry().get("kind")), name instanceof String s ? s : ""));
    }
    fastExtras = List.copyOf(out);
  }

  /**
   * Wave 35D v2 fast {@code linkRoot}: the wired image already carries the
   * validating link's complete execution plan, so this verifies every
   * row's digests (zero {@code .link.json} inflation for shared-boot
   * modules; non-shared rows ingest their manifest in
   * {@code verifyFastRows}), rebuilds the link state from the plan, and
   * runs the exact same begin-lazy-scope, define, fill, extras, commit,
   * publish, and demand-hook sequence as the validating path.
   */
  private Info[] linkRootFast(Map<String, Object> rootId, String declaringModule,
      int arity, List<String> argReps, List<String> resultReps)
      throws Refused, Loader.Rejected, Json.Refused {
    WiredImage.FastPlan plan = wired.fastPlan();
    if (plan == null) {
      throw new Refused("wired-image: fast plan missing");
    }
    if (!plan.rootDeclaringModule.equals(declaringModule)) {
      throw new Refused("wired-image: fast plan root mismatch");
    }
    clearFastContext();
    verifyFastRows(plan);
    List<FastExtraLink> extras = populateFastPlan(plan);
    fastPlanActive = true;
    String entryModule;
    String secondModule;
    entryModule = qmidForModulePrefix(
        plan.modules.get(plan.entryModule).modulePrefix, wired.moduleAt(plan.entryModule));
    secondModule = plan.secondModule == -1 ? null
        : qmidForModulePrefix(
            plan.modules.get(plan.secondModule).modulePrefix, wired.moduleAt(plan.secondModule));
    // The validating link recorded this same context for a later emit;
    // a fast link re-records it so emit-after-fast stays exact.
    fastRootDeclaringModule = declaringModule;
    try {
      fastRootIdKey = key(rootId);
    } catch (Refused refused) {
      throw new Refused("wired-image: fast plan root mismatch");
    }
    fastRootIsCaf = plan.isCafRoot;
    fastEntryArity = arity;
    fastEntryArgReps = List.copyOf(argReps);
    fastEntryResultReps = List.copyOf(resultReps);
    fastEntryModule = entryModule;
    fastEntryLabel = plan.entryLabel;
    fastEntryKey = plan.entryKey;
    fastSecondModule = secondModule;
    fastSecondLabel = plan.secondLabel;
    fastExtras = List.copyOf(extras);
    List<String> seeds = new ArrayList<>();
    seeds.add(entryModule);
    if (secondModule != null) {
      seeds.add(secondModule);
    }
    // Scoped exception-renderer root (see Note [Scoped Exception Renderer
    // Root]): when the recorded extras carry it, its module joins the
    // eager closure exactly like the validating path's seed.
    if (fastRendererExtraPresent() && fastIndexOf.containsKey(EXCEPTION_RENDERER_MODULE)) {
      String rendererQualified = qmidForModulePrefix(
          plan.modules.get(fastIndexOf.get(EXCEPTION_RENDERER_MODULE)).modulePrefix,
          EXCEPTION_RENDERER_MODULE);
      if (!seeds.contains(rendererQualified)) {
        seeds.add(rendererQualified);
      }
    }
    // Wave 33D: the fast link always scopes lazy (no flag): every row
    // is already digest-verified above, and only the entry closure's
    // classes load now. Deferred modules materialize on first touch.
    beginFastLazyScope(seeds);
    // W15-FIX3: drop any prior linker's demand hooks before opening
    // this link's CAF stage, exactly like the validating path.
    clearAllDemandHooks();
    Code entryCode;
    inLinkWave = true;
    // Wave 33G: the initial wave is the eager set; define and fill read
    // it to separate same-wave imports (direct, zero proxy) from
    // deferred ones (exact proxy, intra-SCC included).
    currentWaveBits = fastEager;
    CafRegistry.beginLinkStage();
    try {
      entryCode = instance(entryModule);
      fillCafs();
      registerFastExtras(extras);
      CafRegistry.commitLinkStage();
      fastCommitted = true;
    } catch (Throwable t) {
      CafRegistry.abortLinkStageIfActive();
      throw t;
    } finally {
      currentWaveBits = null;
      inLinkWave = false;
    }
    checkFormalArity();
    // W15-FIX3: arm only after commit and export registration complete.
    armDemandHookIfDeferred();
    resolveExceptionRenderer();
    if (plan.isCafRoot) {
      int label = plan.entryLabel;
      Object cell = cafCell(
          "program entry root " + pretty(rootId), entryModule, plan.entryKey, label);
      if (!(cell instanceof Thunk)) {
        throw refused("program entry root ", pretty(rootId), " declared in "
, declaringModule, " has a non-thunk registry resident: "
, cell.getClass().getName());
      }
      Info first = CafEntryOps.entry(
          cell, pretty(rootId) + " declared in " + declaringModule);
      if (secondModule == null) {
        return new Info[] {first, null};
      }
      Code code2 = instances.get(secondModule);
      if (code2 == null) {
        throw new Refused("flushStdHandles module not instantiated");
      }
      return new Info[] {first, fastInfoAt(code2, plan.secondLabel, "second root")};
    }
    Info first = fastInfoAt(entryCode, plan.entryLabel, "program entry");
    if (secondModule == null) {
      return new Info[] {first, null};
    }
    Code code2 = instances.get(secondModule);
    if (code2 == null) {
      throw new Refused("flushStdHandles module not instantiated");
    }
    return new Info[] {first, fastInfoAt(code2, plan.secondLabel, "second root")};
  }

  /**
   * Wave 35D v2: verify every wired row before any class is defined. The
   * image must carry the current replay epoch: matching digests prove a
   * manifest/class pair is the one recorded at emission, not that the
   * emission predates the v3 link schema, so a pre-epoch image refuses
   * here even when every digest matches. A shared-boot row covered by
   * the Leyden digest table marks its shards verified with zero
   * inflation (epoch plus digest pinning is its freshness proof); every
   * other row ingests exactly its own manifest through the validating
   * ingest (duplicate candidates refuse, pre-v3 and malformed manifests
   * refuse, forwarded rows are shape-checked) and then runs the same
   * class verification as the validating path, forwarding proof
   * included. Replay itself is unchanged for epoch-current images.
   */
  private void verifyFastRows(WiredImage.FastPlan plan)
      throws Refused, Loader.Rejected, Json.Refused {
    if (wired.replayEpoch() != WiredImage.REPLAY_EPOCH) {
      throw new Refused("wired-image: stale replay epoch " + wired.replayEpoch()
          + ", this runtime requires " + WiredImage.REPLAY_EPOCH);
    }
    List<String> table = wired.modules();
    if (plan.modules.size() != table.size()) {
      throw new Refused("wired-image: fast plan module count mismatch");
    }
    for (int i = 0; i < table.size(); i++) {
      String module = table.get(i);
      WiredImage.Row row = wired.row(module);
      WiredImage.FastModule fast = plan.modules.get(i);
      if (row == null || fast == null) {
        throw refused("wired-image: module ", module, " missing from fast plan");
      }
      // Same namespace confinement the validating link enforced (RC-16):
      // the row's class must live under the plan's module prefix.
      if (!row.className.equals(fast.modulePrefix)
          && !row.className.startsWith(fast.modulePrefix + "$")) {
        throw refused("wired-image: fast plan mismatch for module ", module);
      }
      // Exact (unit, module) identity from the row's class prefix (the
      // wired table itself is bare-name keyed and cannot represent
      // simultaneous same-name units; a second unit's manifest for this
      // bare name refuses the fast replay fail-closed below).
      String qualified = qmidForModulePrefix(fast.modulePrefix, module);
      if (bootParentForTests == null && matchesTrustedSharedBoot(qualified, row)) {
        verifiedShards.add(qualified);
        bootVerified.add(qualified);
        trustedSharedBoot.add(qualified);
        continue;
      }
      if (lazyJar != null && !linkJsonByModule.containsKey(qualified)) {
        List<String> candidates = manifestCandidates.get(qualified);
        if (candidates == null || candidates.isEmpty()) {
          throw refused("no manifest for module ", module);
        }
        for (String other : manifestCandidates.keySet()) {
          if (!other.equals(qualified) && moduleName(other).equals(module)) {
            throw refused(candidates.get(0), ": duplicate manifest for module ", module,
                " of unit ", unitName(other), " shadows the wired unit ", unitName(qualified));
          }
        }
        if (candidates.size() > 1) {
          throw refused(candidates.get(0), ": duplicate manifest for module ", module, " of unit ", unitName(qualified));
        }
        // Digest before decode: fetch the raw manifest bytes and check
        // them against the wired row FIRST, so a tampered manifest
        // refuses as Loader.Rejected ("manifest digest mismatch", the
        // typed verdict the validating wired path gives) instead of
        // surfacing as a Json.Refused parse error from ingest. Only
        // digest-verified bytes enter the validating ingest below
        // (format/version-3/ABI gate, forwarded-row shape checks,
        // binding indexing); with the manifest registered,
        // verifyClassBytes also forces the GhcForwarders proof against
        // the digest-verified class bytes.
        byte[] rawManifest;
        try {
          rawManifest = lazyJar.fetch(candidates.get(0));
        } catch (java.io.IOException e) {
          throw jsonRefused(candidates.get(0), ": cannot read manifest: ", e.getMessage());
        }
        if (!java.security.MessageDigest.isEqual(
            WiredImage.sha256(rawManifest), row.linkJsonSha)) {
          throw rejected("wired-image: manifest digest mismatch for module ", qualified);
        }
        if (fetchedManifests.add(candidates.get(0))) {
          ingestFetchedManifest(candidates.get(0), rawManifest);
        }
      }
      verifyClassBytes(qualified, row.className, fast.modulePrefix);
    }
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
    Binding renderer = reachExceptionRenderer(starts, extraExc);
    planStarts(starts);
    // W15-4: eager = entry closure plus the returned secondary root's
    // closure (no-op when lazy is off).
    List<String> seeds = new ArrayList<>(List.of(entry.module()));
    if (second != null) {
      seeds.add(second.module());
    }
    if (renderer != null && !seeds.contains(renderer.module())) {
      seeds.add(renderer.module());
    }
    beginLazyScope(seeds);
    // W15-FIX3: drop any prior linker's demand hooks before opening
    // this link's CAF stage (mirrors the per-new-link foreign-export
    // reset), so initial export registration cannot re-enter a stale hook.
    clearAllDemandHooks();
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
    resolveExceptionRenderer();
    // Wave 35D v2: record the validating CAF-root link for emitWiredImage
    // (the CAF-root call shape is fixed: arity 1, no physical args, one
    // lifted result — enforced by the caller before delegating here).
    captureFastContext(rootId, declaringModule, entry, second, extraExc, 1,
        List.of(), List.of("lifted"), true);
    int label = Json.num(entry.entry().get("label"), "label");
    Object cell = cafCell(
        "program entry root " + pretty(rootId), entry.module(), entryKey, label);
    if (!(cell instanceof Thunk)) {
      throw refused("program entry root ", pretty(rootId), " declared in "
, declaringModule, " has a non-thunk registry resident: "
, cell.getClass().getName());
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
   * Wave 33E-P2 fix: resolve one plan-carried constructor that lives in
   * an unplanned (orphan-home) module. The constructor key is the
   * rendered id JSON, so its home module parses back out; fetching and
   * indexing that manifest mirrors the validating link exactly (which
   * parses it through the static USE edge). Map-backed links indexed
   * every manifest at construction, so the miss path only ever fires
   * for lazy jars. Returns null when the key carries no module or the
   * module has no manifest (callers refuse exactly as before).
   */
  private Info ensureConstructorIndexed(String conKey) throws Refused, Json.Refused {
    Info info = constructors.get(conKey);
    if (info != null) {
      return info;
    }
    String home = constructorHomeModule(conKey);
    if (home != null && ensureManifestParsed(home)) {
      return constructors.get(conKey);
    }
    return null;
  }

  /** Extract the home module from a rendered constructor key, or null. */
  private static String constructorHomeModule(String conKey) {
    try {
      Object parsed = Json.parse(
          conKey.getBytes(java.nio.charset.StandardCharsets.UTF_8), Json.MAX_MANIFEST_DEPTH);
      Object module = Json.obj(parsed, "constructor key").get("module");
      return module instanceof String s && !s.isEmpty() ? s : null;
    } catch (Json.Refused | RuntimeException e) {
      return null;
    }
  }

  /** Bounds-checked qualified identity for one wired table index (corrupt indices refuse, never fault). */
  private String fastQmidAt(WiredImage.FastPlan plan, int idx) throws Refused {
    String bare = wired.moduleAt(idx);
    return qmidForModulePrefix(plan.modules.get(idx).modulePrefix, bare);
  }

  /**
   * Wave 35D v2: rebuild the complete link state from a verified fast
   * plan — constructors (published exactly like the validating link),
   * immediate static values, validated static definitions, deferred
   * fills, SCC order, and auxiliary extras. The validating link already
   * ran every manifest check on these exact bytes (digest-verified
   * above), so this replays its outcome without re-parsing anything.
   * Returns the plan-carried extras with runtime owner names.
   */
  private List<FastExtraLink> populateFastPlan(WiredImage.FastPlan plan)
      throws Refused, Loader.Rejected, Json.Refused {
    List<String> table = wired.modules();
    // Wave 33E-P2: the integer side tables resolve before the module
    // loop so per-slot dep indices precompute inline (the arrays fill
    // below once the module loop has validated every entry).
    fastTable = List.copyOf(table);
    fastIndexOf.clear();
    // Both the bare table name and its qualified (unit, module)
    // identity resolve here (see Note [Exact Unit-Module Link
    // Identity]): every other fast-table reader may hold either form.
    List<String> qByIndex = new ArrayList<>(table.size());
    for (int i = 0; i < table.size(); i++) {
      String q = qmidForModulePrefix(plan.modules.get(i).modulePrefix, table.get(i));
      qByIndex.add(q);
      fastIndexOf.put(table.get(i), i);
      fastIndexOf.put(q, i);
    }
    fastImportDepIdx = new int[table.size()][];
    for (int i = 0; i < table.size(); i++) {
      WiredImage.FastModule fast = plan.modules.get(i);
      for (WiredImage.FastCon c : fast.constructors) {
        byte[] rb = new byte[c.sem.size()];
        for (int f = 0; f < rb.length; f++) {
          rb[f] = repCode(c.sem.get(f));
        }
        String[] sem = c.sem.toArray(new String[0]);
        Info fresh = Info.constructor(c.pretty, c.tag, rb, sem);
        constructors.put(c.conKey, fresh);
        LinkerCondyBootstrap.publishInfo(c.conKey, fresh);
        constructorReps.put(c.conKey, List.<Object>copyOf(c.sem));
        attachHeapInfoFromParts(fresh, c.ipeUnit, c.ipeModule, c.ipeName);
      }
    }
    for (WiredImage.FastStaticDef d : plan.staticDefs) {
      // Wave 33E-P2 fix: an unplanned-home (orphan) static's constructor
      // lives in a manifest the fast link never fetched; index it on
      // demand exactly like the validating link instead of refusing.
      Info info = ensureConstructorIndexed(d.conKey);
      if (info == null) {
        throw refused("static ", prettyKey(d.staticKey), " names unknown constructor "
, prettyKey(d.conKey));
      }
      List<StaticArg> resolved = new ArrayList<>(d.args.size());
      for (WiredImage.FastArg a : d.args) {
        resolved.add(fastStaticArg(a, qByIndex));
      }
      if (staticPlans.put(d.staticKey, new StaticPlan(info, List.copyOf(resolved), d.conKey))
          != null) {
        throw refused("wired-image: duplicate static ", prettyKey(d.staticKey));
      }
    }
    for (int i = 0; i < table.size(); i++) {
      String module = table.get(i);
      WiredImage.FastModule fast = plan.modules.get(i);
      Object[] statics = new Object[fast.statics.size()];
      for (int s = 0; s < statics.length; s++) {
        WiredImage.FastStatic slot = fast.statics.get(s);
        if (slot.flavor == WiredImage.FastStatic.ADDR) {
          Addr value = Addr.staticBytes(slot.addrBytes.clone());
          staticValues.put(slot.key, value);
          statics[s] = value;
        } else if (slot.flavor == WiredImage.FastStatic.NULLARY) {
          statics[s] = nullaryValue(slot.key);
        } else {
          statics[s] = null;
        }
      }
      // Every fill slot indexes this module's own statics array (a
      // corrupt image refuses here instead of faulting at fill time).
      List<CafFill> cafFills = new ArrayList<>(fast.cafFills.size());
      for (WiredImage.FastFill f : fast.cafFills) {
        checkFastSlot(module, fast.statics.size(), f.slot, "fill");
        cafFills.add(new CafFill(f.slot, fastQmidAt(plan, f.owner), f.key, f.label, f.shape));
      }
      List<OwnCaf> ownCafs = new ArrayList<>(fast.ownCafs.size());
      for (WiredImage.FastFill f : fast.ownCafs) {
        checkFastSlot(module, fast.statics.size(), f.slot, "fill");
        ownCafs.add(new OwnCaf(f.slot, f.key, f.label, f.shape));
      }
      List<ClosureFunctionFill> closureFunctions = new ArrayList<>(fast.closureFunctions.size());
      for (WiredImage.FastFill f : fast.closureFunctions) {
        checkFastSlot(module, fast.statics.size(), f.slot, "fill");
        closureFunctions.add(
            new ClosureFunctionFill(f.slot, fastQmidAt(plan, f.owner), f.key, f.label, f.shape));
      }
      List<ClosureCafFill> closureCafs = new ArrayList<>(fast.closureCafs.size());
      for (WiredImage.FastFill f : fast.closureCafs) {
        checkFastSlot(module, fast.statics.size(), f.slot, "fill");
        closureCafs.add(
            new ClosureCafFill(f.slot, fastQmidAt(plan, f.owner), f.key, f.label, f.shape));
      }
      // Wave 33H: v4 images carry no static owners (superseded by the
      // derived static-use homes below), so skip the resolve/sort/copy
      // work per module when the list is empty; the Plan still observes
      // the same immutable empty list.
      List<String> owners;
      if (fast.staticOwners.isEmpty()) {
        owners = List.of();
      } else {
        List<String> resolved = new ArrayList<>(fast.staticOwners.size());
        for (int owner : fast.staticOwners) {
          resolved.add(fastQmidAt(plan, owner));
        }
        resolved.sort(null);
        owners = List.copyOf(resolved);
      }
      WiredImage.Row row = wired.row(module);
      if (row == null) {
        throw refused("wired-image: module ", module, " is not in the wired image");
      }
      String[] importModules = new String[row.importTargets.length];
      if (row.importTargets.length != row.importLabels.length) {
        throw refused("wired-image: import wiring mismatch for module ", module);
      }
      int[] importLabels = new int[row.importTargets.length];
      for (int j = 0; j < importModules.length; j++) {
        int target = row.importTargets[j];
        importModules[j] = target == -1 ? null : fastQmidAt(plan, target);
        importLabels[j] = row.importLabels[j];
      }
      Info[] cons = new Info[fast.constructors.size()];
      for (int c = 0; c < cons.length; c++) {
        Info info = constructors.get(fast.constructors.get(c).conKey);
        if (info == null) {
          throw refused("wired-image: constructor missing for module ", module);
        }
        cons[c] = info;
        LinkerCondyBootstrap.publishInfo(fast.constructors.get(c).conKey, info);
        BigNatOps.noteConstructorInfo(info);
      }
      plans.put(qByIndex.get(i), new Plan(row.className, fast.modulePrefix, importModules, importLabels,
          statics, cons, List.copyOf(cafFills), List.copyOf(ownCafs),
          List.copyOf(closureFunctions), List.copyOf(closureCafs), List.copyOf(owners)));
      // Wave 33E-P2: carry the v3 import shapes (null when the image
      // predates shapes) plus pre-resolved integer dep indices so the
      // define/fill loops never hash dep names per slot. The loop runs in
      // table order, so slot i is module index i.
      fastImportShapes.add(row.importShapes);
      int[] depIdx = new int[importModules.length];
      for (int j = 0; j < depIdx.length; j++) {
        Integer at = importModules[j] == null ? null : fastIndexOf.get(importModules[j]);
        depIdx[j] = at == null ? -1 : at;
      }
      fastImportDepIdx[i] = depIdx;
    }
    sccOrder.clear();
    sccOf.clear();
    for (int[] scc : plan.sccOrder) {
      List<String> members = new ArrayList<>(scc.length);
      for (int idx : scc) {
        members.add(fastQmidAt(plan, idx));
      }
      // Wave 33E-P2: integer SCC membership for SCC-closed eager/wave sets.
      fastSccMembers.add(scc.clone());
      int sccId = sccOrder.size();
      for (String member : members) {
        sccOf.put(member, sccId);
        Plan memberPlan = plans.get(member);
        if (memberPlan == null) {
          throw refused("wired-image: SCC member ", member, " not planned");
        }
      }
      sccOrder.add(members);
    }
    staticSlots.clear();
    buildOrder.clear();
    fastStaticHome.clear();
    for (WiredImage.FastSlotList list : plan.staticSlots) {
      List<Slot> slots = new ArrayList<>(list.slots.size());
      for (WiredImage.FastSlot s : list.slots) {
        String ownerModule = fastQmidAt(plan, s.module);
        Plan ownerPlan = plans.get(ownerModule);
        if (ownerPlan == null) {
          throw refused("wired-image: static slot owner ", ownerModule, " not planned");
        }
        checkFastSlot(ownerModule, ownerPlan.statics().length, s.slot, "static use");
        slots.add(new Slot(ownerModule, s.slot));
      }
      if (staticSlots.put(list.key, slots) != null) {
        throw new Refused("wired-image: duplicate static slot list");
      }
    }
    for (WiredImage.FastBuildGroup group : plan.buildOrder) {
      String homeModule = group.home == -1 ? null : fastQmidAt(plan, group.home);
      List<String> keys = new ArrayList<>(group.keys);
      // Every group member must have a recorded definition; a corrupt
      // image refuses here instead of faulting the fill.
      for (String k : keys) {
        if (!staticPlans.containsKey(k)) {
          throw refused("wired-image: static ", prettyKey(k), " built but not defined");
        }
      }
      buildOrder.add(List.copyOf(keys));
      for (String k : keys) {
        if (homeModule == null) {
          // Unplanned home: no fast home recorded (the validating link
          // resolves these through manifest bindings instead). The fill
          // walk below builds them unconditionally, exactly like the
          // eager validating link; unbuildable ones refuse fail-closed
          // via the shared ownerInfo path.
          continue;
        }
        if (fastStaticHome.put(k, homeModule) != null) {
          throw refused("wired-image: static ", prettyKey(k), " built twice in plan");
        }
      }
    }
    // Wave 33F: derive per-module static-use homes (see the field): for
    // every recorded static USE slot, the used static's group home joins
    // the user's wave. Homes resolve through the same name index as the
    // import deps; orphan (home-less) statics build unconditionally, so
    // they contribute no edge.
    // Wave 33H: most modules use no cross-module statics, so allocate
    // the per-module home sets lazily (null = no edges = empty array).
    // Every range check still runs fail-closed before any set fill.
    fastStaticUseHomes = new int[table.size()][];
    List<java.util.Set<Integer>> useHomes = new ArrayList<>(table.size());
    for (int i = 0; i < table.size(); i++) {
      useHomes.add(null);
    }
    for (Map.Entry<String, List<Slot>> e : staticSlots.entrySet()) {
      String homeModule = fastStaticHome.get(e.getKey());
      if (homeModule == null) {
        continue;
      }
      Integer homeIdx = fastIndexOf.get(homeModule);
      if (homeIdx == null) {
        throw refused("wired-image: static use home ", homeModule, " not planned");
      }
      for (Slot s : e.getValue()) {
        Integer userIdx = fastIndexOf.get(s.module());
        if (userIdx == null) {
          throw refused("wired-image: static slot owner ", s.module(), " not planned");
        }
        if (!userIdx.equals(homeIdx)) {
          java.util.Set<Integer> set = useHomes.get(userIdx);
          if (set == null) {
            set = new java.util.TreeSet<>();
            useHomes.set(userIdx, set);
          }
          set.add(homeIdx);
        }
      }
    }
    for (int i = 0; i < table.size(); i++) {
      java.util.Set<Integer> set = useHomes.get(i);
      fastStaticUseHomes[i] =
          set == null ? new int[0] : set.stream().mapToInt(Integer::intValue).toArray();
    }
    fastDirects = List.copyOf(plan.directs);
    // Wave 33D: freeze the integer-indexed side tables. Every table
    // entry is planned (populateFastPlan refused otherwise above), so
    // every index resolves; the canonical maps stay populated for the
    // validating-path readers, tests, and debug dumps. (Table and
    // name index resolve up front for the Wave 33E-P2 dep tables.)
    fastSccOf = new int[table.size()];
    fastPlans = new Plan[table.size()];
    fastCode = new Code[table.size()];
    fastImportTables = new Info[table.size()][];
    fastEager = new boolean[table.size()];
    fastFilled = new boolean[table.size()];
    for (int i = 0; i < table.size(); i++) {
      String module = qByIndex.get(i);
      Integer scc = sccOf.get(module);
      if (scc == null) {
        throw refused("wired-image: SCC member ", module, " not planned");
      }
      fastSccOf[i] = scc;
      Plan memberPlan = plans.get(module);
      if (memberPlan == null) {
        throw refused("wired-image: module ", module, " not planned");
      }
      fastPlans[i] = memberPlan;
    }
    boolean allowFfi = Boolean.getBoolean("ghcjvm.allowUserFfi");
    List<FastExtraLink> extras = new ArrayList<>(plan.extras.size());
    for (WiredImage.FastExtra e : plan.extras) {
      // The user-FFI gate drops foreign exports only (see Note [RTS
      // exception placeholders resolve independently of the FFI gate]):
      // ordinary exception CAFs and the optional scoped renderer extra
      // are core RTS semantics, so replay preserves them (and re-emit
      // therefore records them again) with user FFI off, while a
      // $fstableZC* caf/function extra can never publish here.
      boolean foreignExport = ("function".equals(e.kind) || "caf".equals(e.kind))
          && e.name != null && e.name.startsWith("$fstableZC");
      if (!allowFfi && foreignExport) {
        continue;
      }
      extras.add(new FastExtraLink(
          fastQmidAt(plan, e.module), e.key, e.label, e.kind, e.name));
    }
    return extras;
  }

  /**
   * Wave 35D v2: range-check one plan-carried slot index against its
   * owning statics array. A corrupt image refuses here instead of
   * faulting the fill with an array-bounds crash.
   */
  private static void checkFastSlot(String module, int length, int slot, String what)
      throws Refused {
    if (slot < 0 || slot >= length) {
      throw refused(
          "wired-image: ", what, " slot ", slot, " out of range for module ", module);
    }
  }

  /**
   * Wave 35D v2: resolve one plan-carried {@link Info} label, refusing
   * loudly on a missing label, a foreign exception from the class, or a
   * null carrier (the validating link's manifest labels always resolve).
   */
  private static Info fastInfoAt(Code code, int label, String what) throws Refused {
    Info info;
    try {
      info = code.info(label);
    } catch (RuntimeException e) {
      throw refused("wired-image: ", what, " has no Info at label ", label);
    }
    if (info == null) {
      throw refused("wired-image: ", what, " has no Info at label ", label);
    }
    return info;
  }

  /**
   * Wave 35D v2: one validated static-constructor argument from plan
   * data. Reference flavors resolve exactly like the validating link's
   * {@code firstVisit} outcomes (same keys, owners, labels); the
   * validating link already ran every range, flavor, cycle, and
   * reachability check on these exact bytes.
   */
  private StaticArg fastStaticArg(WiredImage.FastArg a, List<String> table)
      throws Refused, Json.Refused {
    try {
      return switch (a.flavor) {
        case WiredImage.FastArg.WORD -> StaticArg.word(a.word);
        case WiredImage.FastArg.NULLARY -> {
          // Wave 33E-P2 fix: same unplanned-home constructor fetch as
          // the staticDefs loop above.
          if (ensureConstructorIndexed(a.key) == null) {
            throw refused("static names unknown constructor ", prettyKey(a.key));
          }
          yield StaticArg.target(StaticArg.NULLARY, a.key, null, -1);
        }
        case WiredImage.FastArg.ADDR -> {
          Addr value = Addr.staticBytes(a.addrBytes.clone());
          staticValues.putIfAbsent(a.key, value);
          yield StaticArg.target(StaticArg.ADDR, a.key, null, -1);
        }
        case WiredImage.FastArg.FUNC -> StaticArg.target(StaticArg.FUNC, a.key,
            table.get(a.owner), a.label, a.shape);
        case WiredImage.FastArg.CAF -> StaticArg.target(StaticArg.CAF, a.key,
            table.get(a.owner), a.label, a.shape);
        case WiredImage.FastArg.STATIC -> StaticArg.target(StaticArg.STATIC, a.key,
            table.get(a.owner), -1);
        case WiredImage.FastArg.LABEL -> StaticArg.label(a.name, a.what);
        case WiredImage.FastArg.NULL_ADDR -> StaticArg.target(StaticArg.NULL_ADDR, null, null, -1);
        default -> throw refused("wired-image: bad static arg flavor ", a.flavor);
      };
    } catch (IndexOutOfBoundsException e) {
      throw new Refused("wired-image: static arg owner out of range");
    }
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
    if (fastPlanActive) {
      publishWiredImportDirects();
      return;
    }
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
        throw refused("binding ", pretty(e.get("id")), " has no Info at label ", label);
      }
      if (info == null) {
        // VSF-3: no silent skip. Production codegen always materialises a
        // FUNCTION Info, and test stubs must do the same.
        throw refused("binding ", pretty(e.get("id")), " has no Info at label ", label);
      }
      if (info.kind != Abi.FUNCTION) {
        throw refused("binding ", pretty(e.get("id")), " is a manifest function but not a FUNCTION Info");
      }
      int manifestArity = Json.num(e.get("arity"), "arity");
      if (info.formalArity != manifestArity) {
        throw refused("binding ", pretty(e.get("id")), " has formal arity ", info.formalArity
, " but manifest arity ", manifestArity);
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
      if (!moduleName(b.module()).equals(m) || !unitName(b.module()).equals(u)) {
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

  /**
   * True when a manifest refusal is exactly the compiler's zero-width
   * surplus-application deferral (directly, or chained through "use of
   * refused binding ... as a value: <this>"). Only this family is
   * deferred to a runtime fault entry; every other refusal stays a
   * loud link-time refusal.
   */
  static boolean isDeferredZeroWidthRefusal(Object refusal) {
    return refusal instanceof String s
        && s.contains("zero-width argument in an unknown/surplus application is not lowered");
  }

  /** Synthesized entry code for a deferred refused binding: entering it faults. */
  private static final class RefusedBindingCode extends Code {
    private final String reason;
    private Info info;

    RefusedBindingCode(String reason) {
      this.reason = reason;
    }

    void bind(Info info) {
      this.info = info;
    }

    @Override
    public int run(int label, Fiber f) {
      return f.fault(reason);
    }

    @Override
    public Info info(int label) {
      return info;
    }
  }

  /** The synthesized FUNCTION fault entry for a deferred binding (memoized). */
  private Info deferredFaultInfo(String key, Binding target) {
    Info info = deferredFaultInfos.get(key);
    if (info == null) {
      String reason = "use of refused binding " + prettyKey(key) + ": "
          + target.entry().get("refusal");
      RefusedBindingCode code = new RefusedBindingCode(reason);
      info = Info.blockWithFormal(code, -1, Abi.FUNCTION, prettyKey(key), 0, 0, 1, 0, 0);
      code.bind(info);
      deferredFaultInfos.put(key, info);
    }
    return info;
  }

  /** The synthesized THUNK fault entry (CAF twin of {@link #deferredFaultInfo}). */
  private Info deferredFaultThunkInfo(String key, Binding target) {
    Info info = deferredFaultThunkInfos.get(key);
    if (info == null) {
      String reason = "use of refused binding " + prettyKey(key) + ": "
          + target.entry().get("refusal");
      RefusedBindingCode code = new RefusedBindingCode(reason);
      info = Info.blockWithFormal(code, -1, Abi.THUNK, prettyKey(key), 0, 0, 0, 0, 0);
      code.bind(info);
      deferredFaultThunkInfos.put(key, info);
    }
    return info;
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
        throw refused("missing identity ", prettyKey(k));
      }
      if ("refused".equals(b.entry().get("kind"))) {
        if (k.equals(start) || !isDeferredZeroWidthRefusal(b.entry().get("refusal"))) {
          throw refused("reachable binding ", pretty(b.entry().get("id")), " is refused: ", b.entry().get("refusal"));
        }
        // w274: defer to a synthesized fault entry (see field note);
        // keep walking refs so admitted dependencies still join owners.
        deferredFaultInfo(k, b);
        deferredFaultThunkInfo(k, b);
      }
      for (Object r : Json.arr(b.entry().get("refs"), "refs")) {
        Map<String, Object> rm = Json.obj(r, "ref");
        String rk = key(rm);
        // Wave 35D: parse the referenced module's manifest on demand so
        // the walk only inflates manifests of reachable modules. This
        // runs BEFORE the constructor check below: the walk pops refs in
        // reverse list order, so a constructor ref listed after its
        // module's binding refs must not refuse merely because the
        // module is not parsed yet (the validating outcome is identical —
        // a genuinely unknown constructor still refuses below).
        if (rm.get("module") instanceof String refModule) {
          // Exact (unit, module) fetch: the ref identity carries its unit,
          // so a simultaneous same-name module in another unit is parsed
          // independently (see Note [Exact Unit-Module Link Identity]).
          if (rm.get("unit") instanceof String refUnit) {
            ensureManifestParsed(qmid(refUnit, refModule));
          } else {
            ensureManifestParsed(refModule);
          }
        }
        if ("constructor".equals(rm.get("entity"))) {
          if (!constructors.containsKey(rk)) {
            throw refused("missing constructor ", pretty(rm));
          }
          continue;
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
    Map<String, Integer> index = new HashMap<>(64);
    Map<String, Integer> low = new HashMap<>(64);
    Map<String, Plan> checked = new HashMap<>(64);
    Deque<String> sccStack = new ArrayDeque<>();
    Set<String> onStack = new HashSet<>(64);
    int[] nextIndex = {0};
    Deque<ModuleFrame> stack = new ArrayDeque<>();
    for (String rawStart : starts) {
      // Starts are qualified identities; a bare start resolves to its
      // unique unit or refuses ambiguous (absent stays absent for visit).
      String resolved = resolveBareModule(rawStart);
      String start = resolved == null ? rawStart : resolved;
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
      throw refused("no manifest for module ", module);
    }
    Map<String, Object> m = manifests.get(module);
    List<Object> imp = Json.arr(m.get("imports"), "imports");
    String[] importModules = new String[imp.size()];
    int[] importLabels = new int[imp.size()];
    for (int j = 0; j < importModules.length; j++) {
      Map<String, Object> im = Json.obj(imp.get(j), "import");
      if (im.containsKey("forwarded")) {
        throw refused(module, " import ", pretty(im.get("id")), " carries \"forwarded\", which is only permitted on a function definition");
      }
      String k = key(im.get("id"));
      if (!reachable.contains(k)) {
        continue;
      }
      Binding target = bindings.get(k);
      if (target == null || !"function".equals(target.entry().get("kind"))) {
        throw refused(module, " imports ", pretty(im.get("id")), ", which is not a function");
      }
      // N3: missing import fields are Refused, not NPE.
      Object imArity = im.get("arity");
      Object imArgs = im.get("arg_reps");
      if (imArity == null || imArgs == null) {
        throw refused(module, " import ", pretty(im.get("id")), " is missing arity or arg_reps");
      }
      if (!imArity.equals(target.entry().get("arity")) || !imArgs.equals(target.entry().get("arg_reps"))) {
        throw refused(module, " imports ", pretty(im.get("id")), " with arity ", imArity, " and representations "
, imArgs, ", but it has arity ", target.entry().get("arity"), " and representations ", target.entry().get("arg_reps"));
      }
      // C8: result reps must agree (tampered JARs from separate builds).
      // A "forwarded" target has an absent result convention by contract:
      // the import must then carry no "result_reps" key at all (a concrete
      // lane, or a present null from a caller-built map, refuses) — never a
      // guessed convention. Unmarked targets keep the exact C8 comparison.
      Object imResult = im.get("result_reps");
      Object targetResult = target.entry().get("result_reps");
      boolean forwardedTarget = Boolean.TRUE.equals(target.entry().get("forwarded"));
      if (forwardedTarget ? im.containsKey("result_reps")
          : !java.util.Objects.equals(imResult, targetResult)) {
        throw refused(module, " imports ", pretty(im.get("id")), " with result representations "
, imResult, ", but it returns ", targetResult);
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
            throw refused("missing identity ", prettyKey(sk));
          }
          Map<String, Object> id = Json.obj(target.entry().get("id"), "id");
          if (!"binding".equals(id.get("entity")) || id.containsKey("ord")) {
            throw refused("closure slot ", prettyKey(sk), " is not a unique external binding");
          }
          Object targetKind = target.entry().get("kind");
          if ("refused".equals(targetKind)) {
            if (!isDeferredZeroWidthRefusal(target.entry().get("refusal"))) {
              throw refused("reachable binding ", pretty(target.entry().get("id")), " is refused: "
, target.entry().get("refusal"));
            }
            // w274 deferred fault entry: fill resolves via deferredFaultInfos.
            deferredFaultInfo(sk, target);
            deferredFaultThunkInfo(sk, target);
            owners.add(target.module());
            closureFunctions.add(new ClosureFunctionFill(k, target.module(), sk, -1, null));
          } else if ("function".equals(targetKind)) {
            int arity = Json.num(target.entry().get("arity"), "arity");
            if (arity < 1) {
              throw refused("closure slot ", prettyKey(sk), " names a function with formal arity ", arity);
            }
            owners.add(target.module());
            closureFunctions.add(new ClosureFunctionFill(k, target.module(), sk,
                Json.num(target.entry().get("label"), "label"), null));
          } else if ("caf".equals(targetKind)) {
            owners.add(target.module());
            closureCafs.add(new ClosureCafFill(k, target.module(), sk,
                Json.num(target.entry().get("label"), "label"), null));
          } else if ("static".equals(targetKind)) {
            staticSlots.computeIfAbsent(sk, x -> new ArrayList<>()).add(new Slot(module, k));
            deferred.add(sk);
          } else {
            throw refused("closure slot ", prettyKey(sk), " names a binding of unsupported kind ", targetKind);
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
    // Exact owner check: the manifest fetched under this qualified
    // identity must declare that same unit and module (a manifest whose
    // declared identity disagrees is corrupt, never a silent substitute).
    if (isQualified(module) && (!unit.equals(unitName(module)) || !moduleName(module).equals(Json.str(m.get("module"), "module")))) {
      throw refused(module, ": manifest identity mismatch: declared unit ", unit, " module ", m.get("module"));
    }
    String className = Json.str(m.get("class"), "class");
    final String modulePrefix;
    try {
      modulePrefix = modulePrefix(unit, moduleName(module));
    } catch (IllegalArgumentException e) {
      throw refused(module, ": ", e.getMessage());
    }
    if (!className.equals(modulePrefix) && !className.startsWith(modulePrefix + "$")) {
      throw refused(module, ": class ", className, " is outside unit/module namespace ", modulePrefix);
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
        throw refused("cross-unit module cycle through ", members);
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
      // Wave 33D: the fast link walks the integer SCC order (no
      // String-keyed map churn per module); every other path keeps the
      // recorded order exactly.
      if (fastPlanActive && !fastTable.isEmpty()) {
        WiredImage.FastPlan plan = wired.fastPlan();
        Integer startIdx = fastIndexOf.get(start);
        if (startIdx == null) {
          throw refused("entry module ", start, " is not in the wired fast plan");
        }
        for (int[] scc : plan.sccOrder) {
          for (int idx : scc) {
            if (!fastEager[idx]) {
              continue;
            }
            defineModuleAt(idx);
          }
        }
        Code code = fastCode[startIdx];
        if (code == null) {
          throw refused("entry module ", start, " was deferred by lazy shards; "
, "it must be in the eager entry closure");
        }
        CafBootstrap.flushPendingSeals();
        return code;
      }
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
        throw refused("entry module ", start, " was deferred by lazy shards; "
, "it must be in the eager entry closure");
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
      if (dep == null) {
        continue;
      }
      // Fail closed on an import naming no planned module: the old
      // Integer-unboxing comparison faulted with an unchecked
      // NullPointerException instead of the declared typed refusal (this
      // method's contract is NullPointerException-free refusal).
      Integer depScc = sccOf.get(dep);
      if (depScc == null) {
        throw rejected(p.className(), ": import ", dep, " of module ", module
, " is not a planned module");
      }
      if (depScc != self) {
        Code depCode = instances.get(dep);
        if (depCode == null) {
          throw rejected(p.className(), ": import ", dep
, " was never instantiated (lazy shard not materialized)");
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
      throw rejected(p.className(), ": cannot be instantiated: ", e);
    }
    // THUNK/PAP seam (contract §5): trust-mark immediately after
    // construction, before any fiber can observe this instance.
    code.markTrusted();
    instances.put(module, code);
    importTables.put(module, imports);
    // Wave 33D: materialization waves define through this path on fast
    // links too; mirror into the integer tables so the fast fill walk
    // observes wave-defined modules.
    if (fastPlanActive) {
      Integer fastIdx = fastIndexOf.get(module);
      if (fastIdx != null) {
        fastCode[fastIdx] = code;
        fastImportTables[fastIdx] = imports;
      }
    }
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
   * Wave 33D: integer-indexed {@link #defineModule} for the fast link.
   * Identical construction and publication (class load, companion
   * load, constructor call, trust-mark, singleton publish), but import
   * wiring and instance caching go through the {@code 0..N-1} side
   * tables. The canonical maps are populated in the same statements so
   * every non-fast reader (tests, debug dumps, extras registration)
   * observes the same state.
   */
  private void defineModuleAt(int idx) throws Loader.Rejected {
    String module = qmidForModulePrefix(fastPlans[idx].modulePrefix(), fastTable.get(idx));
    if (fastCode[idx] != null) {
      return;
    }
    Plan p = fastPlans[idx];
    int self = fastSccOf[idx];
    // Wave 33G: shape-absent (v1/v2) owners keep the legacy intra-SCC
    // eager rule below; shaped owners resolve every deferred import
    // through the wave rule (same-wave: blank for the fill; deferred:
    // exact proxy), intra-SCC slots included.
    boolean shapedOwner = idx < fastImportShapes.size() && fastImportShapes.get(idx) != null;
    Info[] imports = new Info[p.importModules().length];
    for (int j = 0; j < imports.length; j++) {
      int depIdx = idx < fastImportDepIdx.length ? fastImportDepIdx[idx][j] : -1;
      if (depIdx < 0) {
        String dep = p.importModules()[j];
        if (dep == null) {
          continue;
        }
        // Pre-v3-image fallback (no integer table): resolve the old way.
        Integer resolved = fastIndexOf.get(dep);
        if (resolved == null || fastSccOf[resolved] == self) {
          continue;
        }
        depIdx = resolved;
      } else if (fastSccOf[depIdx] == self && !shapedOwner) {
        continue;
      }
      Code depCode = fastCode[depIdx];
      if (depCode != null) {
        // Already defined (this or an earlier wave): direct, zero proxy.
        imports[j] = depCode.info(p.importLabels()[j]);
        continue;
      }
      if (currentWaveBits != null && depIdx < currentWaveBits.length
          && currentWaveBits[depIdx]) {
        // Same wave: every member is defined before the fill, which
        // resolves this slot directly — zero proxy allocation.
        continue;
      }
      // Wave 33G: planned but deferred import, intra- and extra-SCC
      // alike. A v3 shape builds an exact proxy (materializes on first
      // entry); without one we keep the old fail-closed refusal.
      imports[j] = lazyImportProxy(idx, j, depIdx, p.importLabels()[j]);
    }
    Class<?> cls = loadModuleClass(module, p);
    Code code;
    try {
      code = (Code) cls.getConstructor(Info[].class, Object[].class, Info[].class)
          .newInstance(imports, p.statics(), p.constructors());
    } catch (ReflectiveOperationException e) {
      throw rejected(p.className(), ": cannot be instantiated: ", e);
    }
    code.markTrusted();
    fastCode[idx] = code;
    fastImportTables[idx] = imports;
    instances.put(module, code);
    importTables.put(module, imports);
    LinkerCondyBootstrap.publish(codeSingletonSymbol(p.className()), code);
  }

  /**
   * Wave 33E-P2: deferred owner of one lazy import proxy slot. The proxy
   * {@code Info} carries the exact recorded shape; the target resolves
   * (and the import arrays patch) on first entry through {@link
   * LazyImportCode}.
   */
  private record LazyImportTarget(int ownerIdx, int label) {}

  /**
   * Wave 33E-P2: entry funnel for lazy import proxies. Every override
   * funnels into {@link #run}: the {@code runDirect*} defaults in {@link
   * Code} all delegate to {@code run}, the generated {@code b$direct}
   * methods do not exist on this class (so {@code directEntry()} and
   * {@code unboxedEntry()} resolve null and callers take their designed
   * fallback path), and the proxy {@code Info} identity is stable from
   * link time, so generic apply, PAP capture, and slot patching all see
   * one object. Never published as a module singleton; never trusted.
   */
  private static final class LazyImportCode extends Code {
    private final Linker link;
    private final int ownerIdx;
    private final int label;
    private Info proxy;

    /**
     * Wave 34AH: steady-state cache of the resolved owner entry. The first
     * enter through {@link #run} resolves via {@link
     * Linker#enterLazyImport} (synchronized materialization plus proxy
     * patch) and records the winning {@link Code} here; every later enter
     * tail-calls it directly with no monitor, no map scan, and no import
     * re-resolution. Sound: a defined owner entry is never replaced (define
     * paths only fill null slots), and the volatile write is program-ordered
     * after the resolving thread's materialization, so any reader of a
     * non-null entry observes a fully constructed target. PAPs created
     * pre-patch keep their proxy identity and still reach the identical
     * real entry; only the forwarding cost disappears.
     */
    private volatile Code resolved;

    /**
     * Wave 34AJ: steady-state cache of the resolved owner {@link Info},
     * recorded alongside {@link #resolved}. A {@link Pap} built over the
     * proxy {@link Info} before its owner's wave materialized unwraps to
     * this entry on its next apply, so every later call dispatches through
     * the real entry's compiled direct handle exactly like a post-link Pap.
     * Same publication story as {@link #resolved}: written once the owner
     * is defined (entries are never replaced), read with a volatile load.
     */
    private volatile Info resolvedInfo;

    LazyImportCode(Linker link, int ownerIdx, int label) {
      this.link = link;
      this.ownerIdx = ownerIdx;
      this.label = label;
    }

    void bind(Info proxy) {
      this.proxy = proxy;
    }

    void noteResolved(Code real, Info realInfo) {
      resolved = real;
      resolvedInfo = realInfo;
      if (realInfo != null) {
        // Wave 34AJ: enable the slow-mode direct speculation for this
        // entry (see Apply.directGuard): every proxy-resolution funnel
        // lands here, so patch-time and first-enter recordings mark the
        // same entry exactly once.
        realInfo.markSlowDirectEligible();
      }
    }

    Info resolvedInfo() {
      return resolvedInfo;
    }

    @Override
    public Info info(int label) {
      return proxy;
    }

    @Override
    public int run(int label, Fiber f) {
      Code target = resolved;
      if (target != null) {
        return target.run(this.label, f);
      }
      return link.enterLazyImport(ownerIdx, this.label, f, this);
    }
  }

  /**
   * Wave 33E-P2: build the lazy proxy for one extra-SCC import slot whose
   * owner is planned but not yet materialized. The shape comes from the
   * v3 record (never recomputed from reps); a missing shape or a
   * non-FUNCTION kind refuses exactly like the old eager path instead of
   * guessing. Called only from the fast initial define; waves define
   * their full closure, so a wave-time miss stays fail-closed.
   */
  private Info lazyImportProxy(int ownerIdx, int slot, int depIdx, int label)
      throws Loader.Rejected {
    String dep = fastTable.get(depIdx);
    List<WiredImage.ImportShape> shapes =
        ownerIdx < fastImportShapes.size() ? fastImportShapes.get(ownerIdx) : null;
    WiredImage.ImportShape sh =
        shapes == null || slot >= shapes.size() ? null : shapes.get(slot);
    if (sh == null) {
      throw rejected(fastTable.get(ownerIdx), ": import ", dep
, " was never instantiated (lazy shard not materialized)");
    }
    if (sh.kind != Abi.FUNCTION) {
      throw rejected(fastTable.get(ownerIdx), ": import ", dep
, " recorded kind ", sh.kind, " (not a function)");
    }
    LazyImportCode lazy = new LazyImportCode(this, depIdx, label);
    Info proxy = Info.blockWithFormal(lazy, label, Abi.FUNCTION, sh.name, sh.wordArgs,
        sh.refArgs, sh.formalArity, sh.wordSlots, sh.refSlots);
    lazy.bind(proxy);
    lazyImportProxies.put(proxy, new LazyImportTarget(depIdx, label));
    return proxy;
  }

  /**
   * Wave 33E-P2: materialize the touched owner's wave, patch every
   * materialized import array from the proxy to the real entry, then
   * tail-enter the real code. The proxy never appears on the Haskell
   * stack; post-patch reads hit the real entry directly. Idempotent
   * under races: a concurrent wave either already defined the owner
   * (fast no-op below) or serializes behind it, and a still-missing
   * owner fails loudly instead of entering null.
   */
  private int enterLazyImport(int ownerIdx, int label, Fiber f, LazyImportCode memo) {
    try {
      materializeWaveByIndex(ownerIdx);
      patchLazyProxies(ownerIdx);
    } catch (Refused | Loader.Rejected | Json.Refused e) {
      throw illegalStateCause(e, "lazy import materialization failed for ", fastTable.get(ownerIdx));
    }
    Code real = fastCode[ownerIdx];
    if (real == null) {
      throw illegalState(
          "lazy import owner ", fastTable.get(ownerIdx), " still not materialized");
    }
    if (memo != null) {
      // Wave 34AJ: record the winning entry for Pap-side unwrapping. A null
      // entry keeps the old behavior (no cache, direct run below) instead of
      // introducing a new failure mode on a path that previously ran.
      Info entry = real.info(label);
      if (entry != null) {
        memo.noteResolved(real, entry);
      }
    }
    return real.run(label, f);
  }

  /**
   * Wave 34AJ: unwrap one lazy import proxy {@link Info} to the real owner
   * entry once its wave has materialized, or return the input unchanged when
   * it is not a proxy or its owner is still deferred. Small enough to inline
   * on every hot apply path (one volatile load on proxies, one
   * {@code instanceof} on real entries). The recorded entry is definitionally
   * identical to the proxy (same label, same recorded shape), so the swap is
   * behavior-preserving; only the dispatch cost disappears.
   */
  static Info resolvedImportTarget(Info info) {
    if (info != null && info.code instanceof LazyImportCode lic) {
      Info real = lic.resolvedInfo();
      if (real != null && real.kind == Abi.FUNCTION) {
        return real;
      }
    }
    return info;
  }

  /**
   * Wave 33E-P2: replace every installed proxy targeting a now-defined
   * owner with its real entry, then drop the patched records. Import
   * arrays are the only proxy holders the linker can reach (PAPs
   * created pre-patch keep forwarding through their proxy, which stays
   * sound: the first entry re-checks materialization and forwards, and
   * records the winner in the proxy's steady-state cache so later
   * enters skip re-resolution).
   */
  private void patchLazyProxies(int ownerIdx) throws Refused {
    Code real = fastCode[ownerIdx];
    if (real == null) {
      return;
    }
    java.util.Iterator<Map.Entry<Info, LazyImportTarget>> it =
        lazyImportProxies.entrySet().iterator();
    while (it.hasNext()) {
      Map.Entry<Info, LazyImportTarget> e = it.next();
      if (e.getValue().ownerIdx() != ownerIdx) {
        continue;
      }
      Info entry = real.info(e.getValue().label());
      if (entry == null) {
        throw refused("lazy import owner ", fastTable.get(ownerIdx)
, " has no Info at label ", e.getValue().label());
      }
      Info proxy = e.getKey();
      for (Info[] arr : fastImportTables) {
        if (arr == null) {
          continue;
        }
        for (int j = 0; j < arr.length; j++) {
          if (arr[j] == proxy) {
            arr[j] = entry;
          }
        }
      }
      // Wave 34AJ: wake every Pap that captured this proxy before the patch:
      // the next apply through the stale Pap unwraps to this same entry and
      // thereafter hits the compiled direct fast path. Recording here (rather
      // than only on first enter) covers hot loops whose first post-link call
      // goes through Pap/Apply instead of the proxy Code.
      if (proxy.code instanceof LazyImportCode lic) {
        lic.noteResolved(real, entry);
      }
      it.remove();
    }
  }

  /**
   * Wave 33F: entry funnel for lazy CAF cells. Like {@link LazyImportCode},
   * every override funnels into {@link #run}: the proxy {@code Info}
   * identity is stable from fill time, so every slot naming the CAF (own
   * fills, cross-module fills, closure slots, static-constructor fields)
   * shares the one canonical {@link CafRegistry} cell. The cell is
   * allocation-identical to an eager CAF cell (envless {@link Thunk} with
   * {@code caf} set, registered under the defining key); only its entry
   * code is lazy. Forcing the cell materializes the owner's wave on first
   * touch (while the {@link ThunkUpdate} frame is already pushed, so the
   * real body settles the same cell) and tail-calls the real body. Never
   * published as a module singleton; never trusted.
   */
  private final class LazyCafCode extends Code {
    private final int ownerIdx;
    private final int label;
    /** Registry key of the canonical cell (debugging and refusal text). */
    private final String cafKey;
    /** Recorded entry name; the bound real entry must match it exactly. */
    private final String expectName;
    private Info proxy;

    LazyCafCode(int ownerIdx, int label, String cafKey, String expectName) {
      this.ownerIdx = ownerIdx;
      this.label = label;
      this.cafKey = cafKey;
      this.expectName = expectName;
    }

    void bind(Info proxy) {
      this.proxy = proxy;
    }

    @Override
    public Info info(int label) {
      return proxy;
    }

    @Override
    public int run(int label, Fiber f) {
      return enterLazyCaf(ownerIdx, this.label, cafKey, expectName, f);
    }
  }

  /**
   * Wave 33F: build the lazy CAF cell for one deferred-owner reference
   * (CAF fill, closure CAF slot, or static-constructor CAF field). The
   * shape comes from the v4 record (fail-closed when absent or
   * mis-kinded: without an exact descriptor the owner stays in the wave
   * instead of guessing). The cell registers as the canonical {@link
   * CafRegistry} resident under the defining key, so the owner's later
   * wave adopts it (constructor and fill both take the resident) and
   * every slot shares one evaluation.
   */
  private Object lazyCafCell(String context, String ownerModule, int depIdx,
      String key, int label, WiredImage.ImportShape shape) throws Refused {
    if (shape == null) {
      throw refused(context, " names CAF ", prettyKey(key), " in deferred module "
, ownerModule, " without a recorded shape");
    }
    if (shape.kind != Abi.THUNK) {
      throw refused(context, " names CAF ", prettyKey(key), " which recorded a "
, infoKindName(shape.kind), " shape, not a THUNK");
    }
    String rk = exactCafKey(ownerModule, key);
    Object resident = CafRegistry.lookup(rk);
    if (resident != null) {
      return resident;
    }
    LazyCafCode lazy = new LazyCafCode(depIdx, label, rk, shape.name);
    Info proxy = Info.thunk(lazy, label, shape.name);
    lazy.bind(proxy);
    return CafRegistry.RUNTIME.putIfAbsent(rk, Thunk.cafThunk(proxy));
  }

  /**
   * Wave 33F: materialize the touched CAF owner's wave, then tail-enter
   * the real CAF body. Runs with the claiming fiber's {@link ThunkUpdate}
   * frame already pushed (or before the claim, when the cell is entered
   * through a non-claiming path), so the body's value settles the same
   * canonical cell either way. The bound entry's name must match the
   * recorded shape; any skew fails closed. Idempotent: a materialized
   * owner short-circuits to a direct tail call.
   */
  private int enterLazyCaf(int ownerIdx, int label, String rk, String expectName, Fiber f) {
    try {
      materializeWaveByIndex(ownerIdx);
    } catch (Refused | Loader.Rejected | Json.Refused e) {
      throw illegalStateCause(e, "lazy CAF materialization failed for ", rk);
    }
    Code real = fastCode[ownerIdx];
    if (real == null) {
      throw illegalState(
          "lazy CAF owner ", fastTable.get(ownerIdx), " still not materialized");
    }
    Info entry;
    try {
      entry = real.info(label);
    } catch (RuntimeException e) {
      throw illegalStateCause(e, "lazy CAF ", rk, " has no Info at label ", label);
    }
    if (entry == null || entry.kind != Abi.THUNK) {
      throw illegalState("lazy CAF ", rk, " labels no THUNK info");
    }
    if (!expectName.equals(entry.name)) {
      throw illegalState("lazy CAF ", rk, " labels ", entry.name
, ", not the recorded ", expectName);
    }
    return real.run(label, f);
  }

  /**
   * Wave 33F: build the lazy function proxy for one deferred-owner
   * reference (closure-function fill or static-constructor FUNC field).
   * Same exact-shape contract as {@link #lazyImportProxy}, but the shape
   * comes from the v4 fill/arg record instead of the import table (the
   * proxy is wrapped in a PAP or captured in a static field, so it keeps
   * forwarding through its own entry after the owner's wave; only import
   * arrays are patched).
   */
  private Info lazyFuncProxy(int depIdx, int label, WiredImage.ImportShape shape,
      String context, String key) throws Refused {
    if (shape == null) {
      throw refused(context, " names function ", prettyKey(key)
, " in a deferred module without a recorded shape");
    }
    if (shape.kind != Abi.FUNCTION) {
      throw refused(context, " names function ", prettyKey(key), " which recorded a "
, infoKindName(shape.kind), " shape, not a FUNCTION");
    }
    if (shape.formalArity < 1) {
      throw refused(context, " names function ", prettyKey(key)
, " with formal arity ", shape.formalArity);
    }
    LazyImportCode lazy = new LazyImportCode(this, depIdx, label);
    Info proxy = Info.blockWithFormal(lazy, label, Abi.FUNCTION, shape.name, shape.wordArgs,
        shape.refArgs, shape.formalArity, shape.wordSlots, shape.refSlots);
    lazy.bind(proxy);
    lazyImportProxies.put(proxy, new LazyImportTarget(depIdx, label));
    return proxy;
  }

  /**
   * Wave 33F: table index of a planned-but-not-yet-defined owner on a
   * lazy fast link, or -1 when the reference stays eager (owner already
   * materialized, unplanned, or the link is not a lazy fast link, where
   * the validating path keeps every reference eager).
   */
  private int deferredOwner(String owner) {
    if (lazyEager == null || !fastPlanActive || fastTable.isEmpty()) {
      return -1;
    }
    Integer idx = fastIndexOf.get(owner);
    if (idx == null || fastCode[idx] != null) {
      return -1;
    }
    return idx;
  }

  /**
   * Wave 33F: true when a fill/static-arg edge keeps its owner in the
   * wave. A still-deferred owner with a recorded exact shape resolves
   * through a lazy proxy/cell instead; a shapeless edge stays eager
   * (older images and validating links carry no fill shapes).
   */
  private boolean eagerFillEdge(String owner, WiredImage.ImportShape shape) {
    return shape == null || deferredOwner(owner) < 0;
  }

  /**
   * Wave 33G: true when a recorded shape can build the exact lazy
   * proxy/cell the fill and static-build paths construct from it: the
   * shape must be present, of the wanted {@code Info} kind, and (for
   * functions) of positive formal arity — mirroring {@link
   * #lazyFuncProxy} and {@link #lazyCafCell}'s fail-closed checks. A
   * false here means the edge cannot lazy-resolve, so {@link
   * #closeWaveSet} fail-safes the owner into the wave instead of letting
   * any wave fail or refuse for it.
   */
  private static boolean lazyFillUsable(WiredImage.ImportShape shape, int wantKind, int minArity) {
    if (shape == null || shape.kind != wantKind) {
      return false;
    }
    return shape.formalArity >= minArity;
  }

  /**
   * Wave 33G: the subset of a module's {@code staticOwners} that stay
   * eager wave edges. Shape-absent modules keep every owner (legacy).
   * For shaped modules a FUNC/CAF static-constructor argument with a
   * usable shape resolves through a lazy proxy/cell at build time, so
   * its owner needs no edge; every other edge stays eager — STATIC
   * arguments (whose built value the wave must observe) and FUNC/CAF
   * arguments whose shape is missing or unusable (fail-safe). Scans the
   * statics this module's slots use; the per-run cache in {@link
   * #closeWaveSet} keeps the fixpoint cheap.
   */
  private Set<String> computeEagerStaticOwners(int userIdx) {
    Set<String> eager = new HashSet<>();
    if (userIdx < 0 || userIdx >= fastTable.size()) {
      return eager;
    }
    String user = fastTable.get(userIdx);
    boolean shaped = userIdx < fastImportShapes.size() && fastImportShapes.get(userIdx) != null;
    for (Map.Entry<String, List<Slot>> e : staticSlots.entrySet()) {
      boolean used = false;
      for (Slot s : e.getValue()) {
        if (moduleName(s.module()).equals(user)) {
          used = true;
          break;
        }
      }
      if (!used) {
        continue;
      }
      StaticPlan def = staticPlans.get(e.getKey());
      if (def == null) {
        continue;
      }
      for (StaticArg a : def.args()) {
        if ((a.flavor == StaticArg.FUNC || a.flavor == StaticArg.CAF)
            && a.owner != null) {
          if (!shaped) {
            eager.add(a.owner);
            continue;
          }
          int wantKind = a.flavor == StaticArg.FUNC ? Abi.FUNCTION : Abi.THUNK;
          int minArity = a.flavor == StaticArg.FUNC ? 1 : 0;
          if (!lazyFillUsable(a.shape, wantKind, minArity)) {
            eager.add(a.owner);
          }
        } else if (a.flavor == StaticArg.STATIC && a.owner != null) {
          eager.add(a.owner);
        }
      }
    }
    return eager;
  }

  /**
   * Wave 33F: the eager closure-CAF resident (the live name/kind checks
   * against the defined owner's entry, sharing the one canonical {@link
   * CafRegistry} cell). The deferred branch of {@link #fillOneModule}
   * allocates the demand cell instead and re-checks the recorded shape
   * when the cell is first forced.
   */
  private Object closureCafResident(String context, String owner, String key, int label, String ck)
      throws Refused, Loader.Rejected, Json.Refused {
    Info info = deferredFaultThunkInfos.get(key);
    if (info == null) {
      info = ownerInfo(context, owner, key, label);
    }
    if (!ck.equals(info.name)) {
      throw refused(context, " label resolves to ", info.name);
    }
    if (info.kind != Abi.THUNK) {
      throw refused(context, " labels a ", infoKindName(info.kind), " info, not a THUNK");
    }
    String rk = exactCafKey(owner, key);
    Object resident = CafRegistry.lookup(rk);
    if (resident == null) {
      resident = CafRegistry.RUNTIME.putIfAbsent(rk, Thunk.cafThunk(info));
    }
    return resident;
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
    Set<String> bare = new LinkedHashSet<>();
    for (String q : bootVerified) {
      bare.add(moduleName(q));
    }
    return bare;
  }

  /**
   * Wave 33E-P2 test seam: whether this link populated its plans from
   * the wired fast plan (i.e. {@code linkRootFast} engaged rather than
   * the validating link). The AOT warmup asserts this so a silent
   * fallback can never pass training half-blind.
   */
  boolean fastPathEngagedForTest() {
    return fastPlanActive;
  }

  /**
   * Wave 33E-P2 test seam: number of installed lazy import proxies.
   * Proxies install at initial define for shaped deferred imports and
   * drain as their owners' waves patch the import arrays.
   */
  public int debugLazyProxyCount() {
    return lazyImportProxies.size();
  }

  /**
   * Wave 33E-P2 test seam: the import-table entry for one materialized
   * module slot (a real entry or an installed lazy proxy; null when
   * the module or slot is unknown). Same-package checks use it to
   * prove proxies install, carry exact shapes, enter end-to-end, and
   * patch to the real entry.
   */
  Info debugImportInfo(String module, int slot) {
    Integer idx = fastIndexOf.get(module);
    if (idx == null || idx >= fastImportTables.length) {
      return null;
    }
    Info[] arr = fastImportTables[idx];
    if (arr == null || slot < 0 || slot >= arr.length) {
      return null;
    }
    return arr[slot];
  }

  private final Set<String> bootVerified = new LinkedHashSet<>();
  private final Set<String> trustedSharedBoot = new HashSet<>();

  /**
   * Wave 35D v2: whether the shared-boot digest table (Leyden {@code
   * -XX:AOTCache} training verified) covers this wired row's class,
   * manifest, and companion bytes. v4 table keys are exact ZIP entry
   * paths for both {@code hs/**.class} and {@code hs/**.link.json}; a
   * null {@code linkJsonKey} (v1 images predate manifest paths) declines
   * the trusted path so the caller falls back to fetch-and-verify.
   */
  private static boolean matchesTrustedSharedBoot(
      String internalName, WiredImage.Row row, String linkJsonKey) {
    // Wave 33H: when the test seam owns digests, use the exact Map path
    // (preserves every Wave 35C seam expectation); otherwise answer from
    // the zero-allocation binary-search table with zero per-entry
    // String/byte[32]/map-node allocation.
    if (WiredImage.sharedBootDigestsForTests != null) {
      return matchesTrustedSharedBootMap(internalName, row, linkJsonKey);
    }
    WiredImage.BootDigestTable table = WiredImage.sharedBootDigestTable();
    if (table == null || table.isEmpty()) {
      return false;
    }
    if (!table.matchesDigest(internalName + ".class", row.classSha)) {
      return false;
    }
    if (linkJsonKey == null) {
      return false;
    }
    if (!table.matchesDigest(linkJsonKey, row.linkJsonSha)) {
      return false;
    }
    for (int i = 0; i < row.companionSuffixes.size(); i++) {
      if (!table.matchesDigest(
          internalName + row.companionSuffixes.get(i) + ".class", row.companionShas.get(i))) {
        return false;
      }
    }
    return true;
  }

  private static boolean matchesTrustedSharedBootMap(
      String internalName, WiredImage.Row row, String linkJsonKey) {
    Map<String, byte[]> bootShas = WiredImage.sharedBootDigests();
    if (bootShas.isEmpty()) {
      return false;
    }
    byte[] mainSha = bootShas.get(internalName + ".class");
    if (mainSha == null || !java.security.MessageDigest.isEqual(mainSha, row.classSha)) {
      return false;
    }
    if (linkJsonKey == null) {
      return false;
    }
    byte[] manifestSha = bootShas.get(linkJsonKey);
    if (manifestSha == null
        || !java.security.MessageDigest.isEqual(manifestSha, row.linkJsonSha)) {
      return false;
    }
    for (int i = 0; i < row.companionSuffixes.size(); i++) {
      byte[] compSha = bootShas.get(internalName + row.companionSuffixes.get(i) + ".class");
      if (compSha == null
          || !java.security.MessageDigest.isEqual(compSha, row.companionShas.get(i))) {
        return false;
      }
    }
    return true;
  }

  private boolean matchesTrustedSharedBoot(String module, WiredImage.Row row) {
    if (wired == null) {
      return false;
    }
    return matchesTrustedSharedBoot(row.className, row, wired.linkJsonPath(moduleName(module)));
  }

  /** Whether this link carries a parsed wired image. */
  public boolean hasWiredImage() {
    return wired != null;
  }

  /**
   * Wave 35D Leyden training entry: link {@code
   * GHC.Internal.TopHandler.flushStdHandles} as a {@code linkRoot} program
   * (exact recorded identity, FFI-superset polarity set by the caller) so
   * the record run precompiles the real link path — {@code reach}, Tarjan
   * {@code planStarts}, {@code defineModule}, {@code fillCafs}, the CAF
   * registry, and the boot {@code Code} constructors — into the AOT cache.
   * The caller resets {@link CafRegistry#RUNTIME} between iterations.
   */
  Info[] linkTrainTopHandlerRoot() throws Refused, Loader.Rejected, Json.Refused {
    Binding entry = findEntry("GHC.Internal.TopHandler", "flushStdHandles");
    if (entry == null) {
      throw new Refused("no training root GHC.Internal.TopHandler.flushStdHandles");
    }
    @SuppressWarnings("unchecked")
    Map<String, Object> rootId =
        new java.util.LinkedHashMap<>((Map<String, Object>) entry.entry().get("id"));
    return linkRoot(rootId, moduleName(entry.module()), 1, List.of(), List.of("lifted"));
  }

  /**
   * Wave 35D test seam: modules whose manifests were parsed (proves the
   * fast path inflates zero {@code .link.json} for shared-boot modules).
   */
  Set<String> parsedManifestModules() {
    Set<String> bare = new HashSet<>();
    for (String q : manifests.keySet()) {
      bare.add(moduleName(q));
    }
    return bare;
  }

  /**
   * Wave 35D test seam: modules whose exact manifest bytes were fetched
   * for digest verification (shared-boot modules verified through the
   * Leyden table never appear here).
   */
  Set<String> linkJsonFetchedModules() {
    Set<String> bare = new HashSet<>();
    for (String q : linkJsonByModule.keySet()) {
      bare.add(moduleName(q));
    }
    return bare;
  }

  /**
   * Wave 35D test seam: deterministic constructor dump (key, name, tag,
   * reps) for fast-plan parity checks.
   */
  List<String> debugConstructors() {
    List<String> out = new ArrayList<>();
    for (Map.Entry<String, Info> e : constructors.entrySet()) {
      List<Object> reps = constructorReps.get(e.getKey());
      out.add(e.getKey() + "|" + e.getValue().name + "|" + e.getValue().tag + "|"
          + (reps == null ? "?" : reps.toString()));
    }
    out.sort(null);
    return out;
  }

  /**
   * Wave 35D test seam: deterministic static-definition dump
   * (key, constructor key, arg flavors) for fast-plan parity checks.
   */
  List<String> debugStaticPlans() {
    List<String> out = new ArrayList<>();
    for (Map.Entry<String, StaticPlan> e : staticPlans.entrySet()) {
      StringBuilder sb = new StringBuilder();
      sb.append(e.getKey()).append("|").append(e.getValue().conKey()).append("|");
      for (StaticArg a : e.getValue().args()) {
        sb.append(switch (a.flavor) {
          case StaticArg.WORD -> "W" + a.word;
          case StaticArg.NULLARY -> "N" + a.key;
          case StaticArg.ADDR -> "A" + a.key;
          case StaticArg.FUNC -> "F" + a.owner + ":" + a.label;
          case StaticArg.CAF -> "C" + a.owner + ":" + a.label;
          case StaticArg.STATIC -> "S" + a.key;
          case StaticArg.LABEL -> "L" + a.key;
          case StaticArg.NULL_ADDR -> "Z";
          default -> "?";
        }).append(",");
      }
      out.add(sb.toString());
    }
    out.sort(null);
    return out;
  }

  /** Wave 35D test seam: topological SCC order dump for parity checks. */
  List<String> debugSccOrder() {
    List<String> out = new ArrayList<>();
    for (List<String> scc : sccOrder) {
      List<String> sorted = new ArrayList<>(scc);
      sorted.sort(null);
      out.add(String.join(",", sorted));
    }
    return out;
  }

  /**
   * Wave 35C upfront class check shared by both paths. The eager path keeps
   * the exact {@link Loader#verify} behavior; the lazy path fetches exactly
   * this module's bytes (wired digest pre-check first), runs the same static
   * {@link Loader#check}, and records the module — or resolves it through
   * the pre-verified parent without inflating program bytes at all.
   */
  private void verifyClassBytes(String module, String internalName, String modulePrefix)
      throws Loader.Rejected, Refused, Json.Refused {
    if (lazyJar == null) {
      if (wired != null) {
        verifyWiredRow(module, classBytesOf(module, internalName), linkJsonByModule.get(module));
      }
      loader.verify(internalName, modulePrefix);
      byte[] verified = classBytesOf(module, internalName);
      if (verified != null) {
        checkForwardedAttribute(module, internalName, verified);
      }
      verifiedShards.add(module);
      return;
    }
    byte[] linkJson = linkJsonByModule.get(module);
    if (wired != null) {
      WiredImage.Row row = wired.row(moduleName(module));
      if (row == null) {
        throw refused("wired-image: module ", module, " is not in the wired image");
      }
      if (!row.className.equals(internalName)) {
        throw rejected(
            "wired-image: class mismatch for module ", module, ": image has ", row.className);
      }
      if (linkJson == null
          || !java.security.MessageDigest.isEqual(WiredImage.sha256(linkJson), row.linkJsonSha)) {
        throw rejected("wired-image: manifest digest mismatch for module ", module);
      }
      // Wave 35D shared-Leyden fast path: when JarMain's own shared JAR carries
      // pre-verified boot digests (trained + statically checked via Main --train-boot)
      // and the class, manifest, and all companions match this wired row's SHA-256,
      // resolve straight from AppClassLoader's Leyden AOTCache with zero bytecode
      // inflation and zero Loader.check re-parsing.
      // A module declaring forwarded definitions never takes the
      // zero-inflation shortcut: its evidence is checked against actual
      // bytes below (parent or program bytes, both digest-verified).
      if (bootParentForTests == null && matchesTrustedSharedBoot(module, row)
          && forwardedExpected(module) == null) {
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
          throw rejected("no class ", internalName);
        }
        if (!java.security.MessageDigest.isEqual(WiredImage.sha256(parentBytes), row.classSha)) {
          throw rejected(
              "wired-image: shared boot class mismatch for module ", module);
        }
        Loader.check(internalName, modulePrefix, parentBytes);
        checkForwardedAttribute(module, internalName, parentBytes);
        verifiedParentBytes.put(internalName, parentBytes);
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
    checkForwardedAttribute(module, internalName, bytes);
    checkedBytes.put(internalName, bytes);
    verifiedShards.add(module);
  }

  /** Digest pre-check of one module's exact bytes against its wired row (before {@link Loader#check}). */
  private void verifyWiredRow(String module, byte[] classBytes, byte[] linkJson)
      throws Loader.Rejected {
    WiredImage.Row row = wired.row(moduleName(module));
    if (row == null) {
      throw rejected("wired-image: module ", module, " is not in the wired image");
    }
    if (classBytes == null
        || !java.security.MessageDigest.isEqual(WiredImage.sha256(classBytes), row.classSha)) {
      throw rejected("wired-image: class digest mismatch for module ", module);
    }
    if (linkJson == null
        || !java.security.MessageDigest.isEqual(WiredImage.sha256(linkJson), row.linkJsonSha)) {
      throw rejected("wired-image: manifest digest mismatch for module ", module);
    }
  }

  /** Cross-check the manifest-resolved imports against the wired integer wiring. */
  private void checkWiredImports(String module, String[] importModules, int[] importLabels)
      throws Loader.Rejected {
    WiredImage.Row row = wired.row(moduleName(module));
    if (row == null) {
      throw rejected("wired-image: module ", module, " is not in the wired image");
    }
    if (row.importTargets.length != importModules.length
        || row.importLabels.length != importLabels.length) {
      throw rejected("wired-image: import wiring length mismatch for module ", module);
    }
    for (int j = 0; j < importModules.length; j++) {
      int expected;
      if (importModules[j] == null) {
        expected = -1;
      } else {
        expected = wired.indexOf(moduleName(importModules[j]));
        if (expected < 0) {
          throw rejected(
              "wired-image: import ", importModules[j], " of ", module, " not in image table");
        }
      }
      if (row.importTargets[j] != expected || row.importLabels[j] != importLabels[j]) {
        throw rejected("wired-image: import wiring mismatch for module ", module);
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
      throw rejected("no class ", internalName, ": ", e.getMessage());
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
    // Cold-start: the legacy loop rescanned every planned prefix per archive
    // entry ({@code O(entries x modules)} with a concatenation per pair).
    // Grouping entries by their {@code $}-truncated prefixes first serves
    // each planned prefix in O(1); the fetched set is identical (an entry is
    // a companion of a prefix exactly when the prefix is one of its {@code
    // $}-truncated heads), and fetching stays prefix-independent.
    Map<String, List<String>> entriesByPrefix = new HashMap<>();
    for (String name : lazyJar.entryNames()) {
      if (!name.endsWith(".class") || isSkippedLinkerEntry(name)) {
        continue;
      }
      String internal = name.substring(0, name.length() - ".class".length());
      if (classes.containsKey(internal)) {
        continue;
      }
      int i = 0;
      while ((i = internal.indexOf('$', i)) >= 0) {
        entriesByPrefix
            .computeIfAbsent(internal.substring(0, i), k -> new ArrayList<>())
            .add(name);
        i++;
      }
    }
    for (String prefix : prefixes) {
      List<String> hits = entriesByPrefix.get(prefix);
      if (hits == null) {
        continue;
      }
      for (String name : hits) {
        String internal = name.substring(0, name.length() - ".class".length());
        if (classes.containsKey(internal)) {
          continue;
        }
        byte[] bytes;
        try {
          bytes = lazyJar.fetch(name);
        } catch (java.io.IOException e) {
          throw rejected("no class ", internal, ": ", e.getMessage());
        }
        classes.put(internal, bytes);
        classBytesByInternal.put(internal, bytes);
      }
    }
    this.loader = new Loader(classes);
    // Wave 39 cold-start: the plan phase already ran the identical static
    // check on these identical arrays (see verifyClassBytes). Pre-seed the
    // check record so define does not re-parse what was just verified.
    // Reference equality pins the soundness: only the exact checked array
    // skips (companions fetch fresh here and are always checked at load;
    // parent-byte and shared-boot rows never record into checkedBytes).
    for (Map.Entry<String, Plan> e : plans.entrySet()) {
      Plan p = e.getValue();
      byte[] checked = checkedBytes.get(p.className());
      if (checked != null && checked == classes.get(p.className())) {
        loader.noteChecked(p.className(), p.modulePrefix());
      }
    }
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
    WiredImage.Row row = wired.row(moduleName(module));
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
    // See Note [Cold-Start Shared-Boot Parent-Byte Reuse]: the plan phase
    // already inflated and digest-verified these exact bytes; reuse the
    // recorded array instead of re-inflating and re-hashing. A module
    // whose verify took any other path has no entry and keeps the legacy
    // inflate-compare behavior below.
    byte[] parentBytes = verifiedParentBytes.get(p.className());
    if (parentBytes == null) {
      parentBytes = parentClassBytes(p.className());
      if (parentBytes == null
          || !java.security.MessageDigest.isEqual(WiredImage.sha256(parentBytes), row.classSha)) {
        throw rejected("wired-image: shared boot class mismatch for module ", module);
      }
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
        throw rejected("wired-image: shared boot companion mismatch for ", internal);
      }
      try {
        Loader.check(internal, p.modulePrefix(), companionBytes);
      } catch (Loader.Rejected e) {
        throw rejected("wired-image: shared boot companion rejected for ", internal
, ": ", e.getMessage());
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
   * verified state: sorted module table, exact-byte digests,
   * pre-resolved integer import wiring, and (for {@code linkRoot} links)
   * the pre-computed execution plan. Packaging stores the result at
   * {@code META-INF/ghcjvm/wired-image.bin} (STORED, deterministic); the
   * next cold start verifies against it before any {@code defineClass}.
   */
  public byte[] emitWiredImage() throws Refused {
    if (plans.isEmpty()) {
      throw new Refused("wired-image: nothing planned");
    }
    List<String> table = new ArrayList<>(plans.keySet());
    table.sort(null);
    // The wired table is bare-module keyed (no new schema): two planned
    // units sharing one bare module cannot be represented, so emission
    // refuses fail-closed instead of writing a corrupt table. The
    // validating link that produced this state already succeeded.
    Map<String, Integer> index = new HashMap<>();
    for (int i = 0; i < table.size(); i++) {
      String bare = moduleName(table.get(i));
      if (index.putIfAbsent(bare, i) != null) {
        throw refused("wired-image: module ", bare,
            " is planned from multiple units; the wired image cannot represent it");
      }
    }
    List<WiredImage.Row> rows = new ArrayList<>(table.size());
    Map<String, String> paths = new HashMap<>();
    for (String module : table) {
      Plan plan = plans.get(module);
      byte[] classBytes = classBytesByInternal.get(plan.className());
      byte[] linkJson = linkJsonByModule.get(module);
      if (classBytes == null || linkJson == null) {
        throw refused("wired-image: missing bytes for module ", module);
      }
      String entryPath = manifestEntryByModule.get(module);
      if (entryPath == null) {
        throw refused("wired-image: missing manifest path for module ", module);
      }
      paths.put(moduleName(module), entryPath);
      int[] targets = new int[plan.importModules().length];
      for (int j = 0; j < targets.length; j++) {
        String dep = plan.importModules()[j];
        if (dep == null) {
          targets[j] = -1;
        } else {
          Integer at = index.get(moduleName(dep));
          if (at == null) {
            throw refused("wired-image: import ", dep, " of ", module, " not planned");
          }
          targets[j] = at;
        }
      }
      // Companion order is sorted for deterministic bytes (the legacy
      // HashMap walk order was never observable: only the digest table
      // reads these entries).
      List<String> companionKeys = new ArrayList<>();
      for (String internal : classBytesByInternal.keySet()) {
        if (internal.startsWith(plan.modulePrefix() + "$")) {
          companionKeys.add(internal);
        }
      }
      companionKeys.sort(null);
      List<String> suffixes = new ArrayList<>(companionKeys.size());
      List<byte[]> shas = new ArrayList<>(companionKeys.size());
      for (String internal : companionKeys) {
        suffixes.add(internal.substring(plan.modulePrefix().length()));
        shas.add(WiredImage.sha256(classBytesByInternal.get(internal)));
      }
      // Wave 33E-P2 v3: snapshot exact import shapes from the validating
      // link's real Infos (fail-closed: a null entry or non-FUNCTION kind
      // for a wired dep refuses instead of recording a guess).
      List<WiredImage.ImportShape> shapes = new ArrayList<>(targets.length);
      Info[] wiredImports = importTables.get(module);
      for (int j = 0; j < targets.length; j++) {
        if (targets[j] < 0) {
          shapes.add(null);
          continue;
        }
        Info entry = wiredImports == null ? null : wiredImports[j];
        if (entry == null) {
          throw refused("wired-image: unfilled import slot ", j, " of ", module);
        }
        if (entry.kind != Abi.FUNCTION) {
          throw refused("wired-image: import slot ", j, " of ", module
, " is not a function (kind ", entry.kind, ")");
        }
        shapes.add(new WiredImage.ImportShape(entry.name, entry.kind, entry.wordArgs,
            entry.refArgs, entry.formalArity, entry.wordSlots, entry.refSlots));
      }
      rows.add(new WiredImage.Row(moduleName(module), plan.className(), WiredImage.sha256(classBytes),
          WiredImage.sha256(linkJson), targets, plan.importLabels().clone(), shapes,
          suffixes, shas));
    }
    try {
      if (fastRootDeclaringModule == null) {
        return WiredImage.render(rows);
      }
      return emitWiredImageWithPlan(rows, paths, table, index);
    } catch (java.io.IOException e) {
      throw refused("wired-image: cannot render: ", e.getMessage());
    } catch (Json.Refused e) {
      throw refused("wired-image: cannot plan: ", e.getMessage());
    }
  }

  /**
   * Wave 35D v2: render rows plus the pre-computed {@code linkRoot} plan
   * from this linker's own validated state. Foreign-exporting links
   * (rare FFI jars) record no plan — the cold fork keeps the exact v1
   * manifest path for foreign-export discovery instead.
   */
  private byte[] emitWiredImageWithPlan(List<WiredImage.Row> rows,
      Map<String, String> paths, List<String> table, Map<String, Integer> index)
      throws Refused, Json.Refused, java.io.IOException {
    boolean foreign = false;
    for (FastExtraLink extra : fastExtras) {
      if (extra.name().startsWith("$fstableZC")) {
        foreign = true;
        break;
      }
    }
    if (foreign) {
      return WiredImage.render(rows, paths, null, true);
    }
    List<WiredImage.FastExtra> extras = new ArrayList<>(fastExtras.size());
    for (FastExtraLink extra : fastExtras) {
      Integer at = index.get(moduleName(extra.module()));
      if (at == null) {
        throw refused("wired-image: extra owner ", extra.module(), " not planned");
      }
      if (!"caf".equals(extra.kind()) && !"function".equals(extra.kind())) {
        throw refused("wired-image: extra ", extra.module(), " has kind ", extra.kind());
      }
      extras.add(new WiredImage.FastExtra(at, extra.key(), extra.label(), extra.kind(), extra.name()));
    }
    List<WiredImage.FastDirect> directs = collectFastDirects(index);
    List<WiredImage.FastModule> fastModules = new ArrayList<>(table.size());
    for (String module : table) {
      fastModules.add(emitFastModule(module, index));
    }
    List<String> slotKeys = new ArrayList<>(staticSlots.keySet());
    slotKeys.sort(null);
    List<WiredImage.FastSlotList> slotLists = new ArrayList<>(slotKeys.size());
    for (String slotKey : slotKeys) {
      List<Slot> slots = staticSlots.get(slotKey);
      List<WiredImage.FastSlot> out = new ArrayList<>(slots.size());
      for (Slot s : slots) {
        out.add(new WiredImage.FastSlot(requireTableIndex(index, s.module(), "slot owner"),
            s.index()));
      }
      out.sort((a, b) -> a.module != b.module
          ? Integer.compare(a.module, b.module)
          : Integer.compare(a.slot, b.slot));
      slotLists.add(new WiredImage.FastSlotList(slotKey, out));
    }
    List<WiredImage.FastBuildGroup> groups = new ArrayList<>(buildOrder.size());
    for (List<String> group : buildOrder) {
      Binding home = bindings.get(group.get(0));
      if (home == null) {
        throw refused(
            "wired-image: static ", prettyKey(group.get(0)), " has no home module");
      }
      // The home module is not necessarily planned: a static's home is
      // where its binding is declared, but planning follows import and
      // static-owner edges, so the home can stay unvisited while the
      // static itself is built from another module's group. The cold
      // fork mirrors the validating link's lazy skip (unmaterialized
      // home builds nothing); -1 records the unplanned home exactly.
      Integer homeIndex = index.get(moduleName(home.module()));
      List<String> keys = new ArrayList<>(group);
      keys.sort(null);
      groups.add(new WiredImage.FastBuildGroup(homeIndex == null ? -1 : homeIndex, keys));
    }
    int[][] sccOrder = new int[this.sccOrder.size()][];
    for (int i = 0; i < sccOrder.length; i++) {
      List<String> scc = this.sccOrder.get(i);
      int[] order = new int[scc.size()];
      for (int j = 0; j < order.length; j++) {
        Integer at = index.get(moduleName(scc.get(j)));
        if (at == null) {
          throw refused("wired-image: SCC member ", scc.get(j), " not planned");
        }
        order[j] = at;
      }
      sccOrder[i] = order;
    }
    int entryModule = requireTableIndex(index, fastEntryModule, "entry");
    int secondModule = fastSecondModule == null ? -1 : requireTableIndex(index, fastSecondModule, "second");
    List<WiredImage.FastStaticDef> staticDefs = emitFastStaticDefs(index);
    WiredImage.FastPlan plan = new WiredImage.FastPlan(
        fastRootDeclaringModule, fastRootIdKey, fastRootIsCaf,
        fastEntryArity, fastEntryArgReps, fastEntryResultReps,
        entryModule, fastEntryLabel, fastEntryKey, secondModule, fastSecondLabel,
        sccOrder, fastModules, slotLists, groups, staticDefs, extras, directs);
    return WiredImage.render(rows, paths, plan, false);
  }

  /** Resolve a planned module to its table index (fail-closed internal check). */
  private static int requireTableIndex(Map<String, Integer> index, String module, String what)
      throws Refused {
    Integer at = index.get(moduleName(module));
    if (at == null) {
      throw refused("wired-image: ", what, " module ", module, " not planned");
    }
    return at;
  }

  /**
   * Wave 35D v2: collect the import-direct publications the validating
   * link made, as data. Mirrors {@link #publishImportDirects}' scan
   * exactly (same bindings, same skips), plus the manifest arity the
   * cold fork re-checks against the live {@link Info}. Sorted for
   * deterministic bytes (publication order was never observable).
   */
  private List<WiredImage.FastDirect> collectFastDirects(Map<String, Integer> index)
      throws Refused, Json.Refused {
    List<WiredImage.FastDirect> directs = new ArrayList<>();
    for (String k : reachable) {
      Binding b = bindings.get(k);
      if (b == null) {
        continue;
      }
      Map<String, Object> e = b.entry();
      if (!"function".equals(e.get("kind"))) {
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
      if (!moduleName(b.module()).equals(m) || !unitName(b.module()).equals(u)) {
        continue;
      }
      Object labelRaw = e.get("label");
      if (!(labelRaw instanceof Number)) {
        continue;
      }
      int label = ((Number) labelRaw).intValue();
      int arity = Json.num(e.get("arity"), "arity");
      directs.add(new WiredImage.FastDirect(u, m, n,
          requireTableIndex(index, b.module(), "direct owner"), label, arity));
    }
    directs.sort((a, b) ->
        (a.unit + "\0" + a.module + "\0" + a.name).compareTo(b.unit + "\0" + b.module + "\0" + b.name));
    return directs;
  }

  /**
   * Wave 35D v2: serialize one planned module's link state from the
   * validating link's own tables. Immediate static slots and static
   * arguments are re-derived from the manifest maps (present in every
   * validating link), so the emitter needs no new link-time bookkeeping.
   */
  private WiredImage.FastModule emitFastModule(String module, Map<String, Integer> index)
      throws Refused, Json.Refused {
    Plan plan = plans.get(module);
    if (plan == null) {
      throw refused("wired-image: module ", module, " not planned");
    }
    List<WiredImage.FastCon> cons = new ArrayList<>();
    for (Object c : Json.arr(manifests.get(module).get("constructors"), "constructors")) {
      Map<String, Object> cm = Json.obj(c, "constructor");
      String conKey = key(cm.get("id"));
      Info info = constructors.get(conKey);
      if (info == null) {
        throw refused("wired-image: constructor ", pretty(cm.get("id")), " not linked");
      }
      List<Object> reps = constructorReps.get(conKey);
      if (reps == null) {
        throw refused("wired-image: constructor ", pretty(cm.get("id")), " has no reps");
      }
      List<String> sem = new ArrayList<>(reps.size());
      for (Object rep : reps) {
        sem.add(Json.str(rep, "rep"));
      }
      String[] ipe = constructorIpeByKey.get(conKey);
      if (ipe == null) {
        ipe = new String[] {"", "", ""};
      }
      cons.add(new WiredImage.FastCon(conKey, info.name, info.tag, sem, ipe[0], ipe[1], ipe[2]));
    }
    // Wave 35D v2: immediacy is derived from the manifest slot kind plus
    // the validating link's reachability — never from plan.statics(),
    // whose deferred slots fillCafs already overwrote with built values.
    // This mirrors visit() exactly: address slots are immediate only for
    // reachable addrs, constructor slots always hold the canonical
    // nullary carrier, everything else defers to fillCafs.
    List<Object> manifestStatics = Json.arr(manifests.get(module).get("statics"), "statics");
    if (manifestStatics.size() != plan.statics().length) {
      throw refused("wired-image: statics length mismatch for module ", module);
    }
    List<WiredImage.FastStatic> statics = new ArrayList<>(plan.statics().length);
    for (int i = 0; i < plan.statics().length; i++) {
      Map<String, Object> sm = Json.obj(manifestStatics.get(i), "static");
      String kind = Json.str(sm.get("kind"), "kind");
      String slotKey = key(sm.get("id"));
      if ("addr".equals(kind) && reachable.contains(slotKey)) {
        statics.add(new WiredImage.FastStatic(
            WiredImage.FastStatic.ADDR, slotKey, addrBytesOf(slotKey)));
      } else if ("constructor".equals(kind)) {
        statics.add(new WiredImage.FastStatic(WiredImage.FastStatic.NULLARY, slotKey, null));
      } else {
        statics.add(new WiredImage.FastStatic(WiredImage.FastStatic.DEFERRED, "", null));
      }
    }
    // Wave 33F: v4 emits no plan static owners. The wave closure derives
    // static-use homes from the slot lists instead, and deferred
    // function/CAF references resolve through lazy proxies/cells, so the
    // eager owner list would only reintroduce the static/CAF wave
    // explosion it once closed over. (The validating plan still records
    // owners for its own legacy scope walk.)
    return new WiredImage.FastModule(plan.modulePrefix(), cons, statics,
        emitFastFills(plan.cafFills(), module, index), emitFastFills(plan.ownCafs(), module, index),
        emitFastFills(plan.closureFunctions(), module, index),
        emitFastFills(plan.closureCafs(), module, index),
        List.of());
  }

  /**
   * Wave 35D v2: every validated static definition, resolved through its
   * home module's manifest (a definition's home is where its binding is
   * declared, which need not be a planned module). Sorted by key for
   * deterministic bytes. Unvalidated manifest defs are dead weight the
   * validating link never filled, so only validated defs are recorded.
   */
  private List<WiredImage.FastStaticDef> emitFastStaticDefs(Map<String, Integer> index)
      throws Refused, Json.Refused {
    List<String> keys = new ArrayList<>(staticPlans.keySet());
    keys.sort(null);
    List<WiredImage.FastStaticDef> out = new ArrayList<>(keys.size());
    for (String defKey : keys) {
      StaticPlan washing = staticPlans.get(defKey);
      Binding home = bindings.get(defKey);
      if (home == null) {
        throw refused("wired-image: static ", prettyKey(defKey), " has no home module");
      }
      Map<String, Map<String, Object>> defs = moduleStaticDefs(home.module());
      if (!defs.containsKey(defKey)) {
        throw refused("wired-image: static ", prettyKey(defKey)
, " has no static_def in ", home.module());
      }
      List<WiredImage.FastArg> args = new ArrayList<>(washing.args().size());
      for (StaticArg a : washing.args()) {
        args.add(emitFastArg(a, index));
      }
      out.add(new WiredImage.FastStaticDef(defKey, washing.conKey(), args));
    }
    return out;
  }

  /** Wave 35D v2: raw bytes of one addr binding (mirrors {@link #addrValue}). */
  private byte[] addrBytesOf(String key) throws Refused {
    Binding b = bindings.get(key);
    if (b == null || !"addr".equals(b.entry().get("kind"))) {
      throw refused("wired-image: static address ", prettyKey(key), " is not an addr binding");
    }
    Object raw = b.entry().get("bytes");
    if (!(raw instanceof String hex)) {
      throw refused("wired-image: static address ", prettyKey(key), " has no bytes");
    }
    if ((hex.length() & 1) != 0 || !hex.equals(hex.toLowerCase(java.util.Locale.ROOT))) {
      throw refused(
          "wired-image: static address ", prettyKey(key), " has malformed bytes");
    }
    try {
      return HexFormat.of().parseHex(hex);
    } catch (IllegalArgumentException ex) {
      throw refused(
          "wired-image: static address ", prettyKey(key), " has malformed bytes");
    }
  }

  /**
   * Wave 33F: exact entry shape for one fill, recorded from the
   * validating link's live entry (fail-closed on a missing instance,
   * a missing label, or a mis-kinded entry). A plan-carried shape (a
   * fast link re-emitting its own v4 image, whose owner may still be
   * deferred) is reused after a kind re-check instead.
   */
  private WiredImage.ImportShape fillShape(String context, String ownerModule, int label,
      int wantKind, WiredImage.ImportShape planShape) throws Refused {
    if (planShape != null) {
      if (planShape.kind != wantKind) {
        throw refused("wired-image: fill ", context, " recorded kind "
, planShape.kind, ", not ", wantKind);
      }
      return planShape;
    }
    Code owner = instances.get(ownerModule);
    if (owner == null) {
      throw refused(
          "wired-image: fill ", context, " owner ", ownerModule, " was never instantiated");
    }
    Info info;
    try {
      info = owner.info(label);
    } catch (RuntimeException e) {
      throw refused("wired-image: fill ", context, " has no Info at label ", label
, " in ", ownerModule);
    }
    if (info == null) {
      throw refused("wired-image: fill ", context, " has no Info at label ", label
, " in ", ownerModule);
    }
    if (info.kind != wantKind) {
      throw refused("wired-image: fill ", context, " labels a ", infoKindName(info.kind)
, " info, not a ", infoKindName(wantKind));
    }
    return new WiredImage.ImportShape(info.name, info.kind, info.wordArgs, info.refArgs,
        info.formalArity, info.wordSlots, info.refSlots);
  }

  /**
   * Wave 35D v2: one deferred fill with its owner resolved to a table
   * index. Own-CAF fills name their home module through {@code home}.
   */
  private List<WiredImage.FastFill> emitFastFills(
      List<?> fills, String home, Map<String, Integer> index) throws Refused {
    List<WiredImage.FastFill> out = new ArrayList<>(fills.size());
    for (Object f : fills) {
      if (f instanceof CafFill fill) {
        out.add(new WiredImage.FastFill(fill.index(), fill.key(), fill.label(),
            requireTableIndex(index, fill.module(), "fill owner"),
            fillShape("caf " + prettyKey(fill.key()), fill.module(), fill.label(),
                Abi.THUNK, fill.shape())));
      } else if (f instanceof OwnCaf own) {
        out.add(new WiredImage.FastFill(own.index(), own.key(), own.label(),
            requireTableIndex(index, home, "fill owner"),
            fillShape("own-caf " + prettyKey(own.key()), home, own.label(),
                Abi.THUNK, own.shape())));
      } else if (f instanceof ClosureFunctionFill fun) {
        out.add(new WiredImage.FastFill(fun.index(), fun.key(), fun.label(),
            requireTableIndex(index, fun.owner(), "fill owner"),
            fillShape("closure function " + prettyKey(fun.key()), fun.owner(), fun.label(),
                Abi.FUNCTION, fun.shape())));
      } else if (f instanceof ClosureCafFill caf) {
        out.add(new WiredImage.FastFill(caf.index(), caf.key(), caf.label(),
            requireTableIndex(index, caf.owner(), "fill owner"),
            fillShape("closure caf " + prettyKey(caf.key()), caf.owner(), caf.label(),
                Abi.THUNK, caf.shape())));
      } else {
        throw new Refused("wired-image: unknown fill");
      }
    }
    return out;
  }

  /** Wave 35D v2: one validated static argument with owner names resolved. */
  private WiredImage.FastArg emitFastArg(StaticArg a, Map<String, Integer> index) throws Refused {
    return switch (a.flavor) {
      case StaticArg.WORD -> new WiredImage.FastArg(WiredImage.FastArg.WORD, a.word,
          "", -1, -1, "", null, null, null);
      case StaticArg.NULLARY -> new WiredImage.FastArg(WiredImage.FastArg.NULLARY, 0,
          a.key, -1, -1, "", null, null, null);
      case StaticArg.ADDR -> new WiredImage.FastArg(WiredImage.FastArg.ADDR, 0,
          a.key, -1, -1, "", null, addrBytesOf(a.key), null);
      case StaticArg.FUNC -> new WiredImage.FastArg(WiredImage.FastArg.FUNC, 0,
          a.key, requireTableIndex(index, a.owner, "static arg owner"), a.label, "", null, null,
          fillShape("static func " + prettyKey(a.key), a.owner, a.label,
              Abi.FUNCTION, a.shape));
      case StaticArg.CAF -> new WiredImage.FastArg(WiredImage.FastArg.CAF, 0,
          a.key, requireTableIndex(index, a.owner, "static arg owner"), a.label, "", null, null,
          fillShape("static caf " + prettyKey(a.key), a.owner, a.label, Abi.THUNK, a.shape));
      case StaticArg.STATIC -> new WiredImage.FastArg(WiredImage.FastArg.STATIC, 0,
          a.key, requireTableIndex(index, a.owner, "static arg owner"), -1, "", null, null, null);
      case StaticArg.LABEL -> new WiredImage.FastArg(WiredImage.FastArg.LABEL, 0,
          "", -1, -1, a.key, a.what, null, null);
      case StaticArg.NULL_ADDR -> new WiredImage.FastArg(WiredImage.FastArg.NULL_ADDR, 0,
          "", -1, -1, "", null, null, null);
      default -> throw new Refused("wired-image: bad static arg flavor");
    };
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
   * Wave 33D: unconditional entry-closure scope for the fast link (no
   * flag). The fast plan's rows are all digest-verified before this
   * runs, so deferring outside-closure modules is sound: the closure
   * walk uses the same successor edges {@link #plan} uses (CAF fills,
   * closure fills, static owners), so no materialized module can name a
   * deferred one through a static slot. Extra-SCC imports are NOT
   * closure edges anymore (Wave 33E-P2): they resolve through exact
   * lazy proxies built from the v3 import shapes, which materialize
   * only the touched module's wave on first entry and then patch the
   * import array. A module whose image predates shapes keeps every
   * import eager (fail-safe: eagerly defined, exactly as before).
   * Marking is SCC-closed only for shape-absent modules (Wave 33G);
   * shaped modules stay module-granular. Walks integer tables (no
   * map churn) and publishes both the {@code lazyEager} set (existing
   * wave machinery) and the {@code fastEager} bits (integer wave loops).
   */
  private void beginFastLazyScope(List<String> seeds) throws Refused {
    boolean[] eagerBits = new boolean[fastTable.size()];
    for (String seed : seeds) {
      Integer idx = fastIndexOf.get(seed);
      if (idx != null) {
        eagerBits[idx] = true;
      }
    }
    // Wave 33E-P2: same edge closure as demand waves (static needs are
    // eager, extra-SCC imports resolve through lazy proxies), closed to
    // fixpoint including static-definition argument owners.
    closeWaveSet(eagerBits);
    fastEager = eagerBits;
    Set<String> eager = new HashSet<>();
    for (int i = 0; i < fastTable.size(); i++) {
      if (eagerBits[i]) {
        eager.add(qmidForModulePrefix(fastPlans[i].modulePrefix(), fastTable.get(i)));
      }
    }
    lazyEager = eager;
  }

  /**
   * Wave 33D: demand-materialize the deferred owner of a link-time Info
   * reference. Fail-closed (today's refusal) while any wave holds its
   * stage or before the initial wave committed — a wave-time miss is a
   * linker defect, never a cold shard. After commit, materializes only
   * the owner's own wave (Wave 33E-P2), not the whole deferred
   * universe, and re-checks; a still missing owner refuses exactly as
   * before.
   */
  private void ensureFastMaterialized(String ownerModule, String context, String key)
      throws Refused, Loader.Rejected, Json.Refused {
    if (instances.containsKey(ownerModule)) {
      return;
    }
    if (!fastPlanActive || !fastCommitted || inLinkWave || !fastIndexOf.containsKey(ownerModule)) {
      throw refused(
          context, " names ", prettyKey(key), ", whose owner ", ownerModule
, " was never instantiated");
    }
    materializeWave(ownerModule);
    if (!instances.containsKey(ownerModule)) {
      throw refused(
          context, " names ", prettyKey(key), ", whose owner ", ownerModule
, " was never instantiated");
    }
  }

  /**
   * Wave 33E-P2: define and fill exactly one deferred module's
   * transitive wave (the module plus every module its define and fill
   * need), in SCC order, then re-run the deferred formal-arity
   * cross-check exactly like {@link #materializeAuxiliary}. The first
   * touch of any deferred owner (lazy import proxy entry, condy miss,
   * CAF miss, demand hook) lands here instead of materializing the
   * whole deferred universe, so a cold fork that executes ~12 modules
   * never defines the other ~155.
   *
   * <p>The wave is closed under the synchronous define/fill edges
   * (shape-absent SCC siblings and imports, eager fills and
   * static-owner edges, static-use homes), so the wave's define and
   * fill never observe a missing owner; a closure miss would otherwise
   * refuse fail-closed (a linker defect, never a cold shard). Deferred
   * shaped imports, CAF/closure fills, and static FUNC/CAF args resolve
   * through exact lazy proxies/cells instead of joining the wave. Reuses
   * {@link #fillCafs} (which skips already filled modules and already
   * built statics) and patches lazy import proxies targeting the wave.
   * Idempotent: an already defined owner returns 0. Does not touch
   * stashed extras (entry roots, registered at the initial wave) and
   * never runs before the initial wave commits (callers refuse first).
   *
   * @return the number of newly defined module classes
   */
  synchronized int materializeWave(String targetModule)
      throws Refused, Loader.Rejected, Json.Refused {
    Integer target = fastIndexOf.get(targetModule);
    if (target == null) {
      throw refused("lazy wave: ", targetModule, " is not a planned module");
    }
    if (fastCode[target] != null) {
      return 0;
    }
    if (!fastPlanActive || !fastCommitted || inLinkWave) {
      throw refused("lazy wave: ", targetModule, " requested outside a committed link");
    }
    boolean[] wave = computeWave(target);
    int before = instances.size();
    inLinkWave = true;
    // Wave 33G: same-wave imports resolve directly in the fill with zero
    // proxy; deferred ones install exact proxies (intra-SCC included).
    currentWaveBits = wave;
    CafRegistry.beginLinkStage();
    try {
      StartupTimings.Scope generatedPhase =
          StartupTimings.begin("generated_class_load_init");
      try {
        for (List<String> scc : sccOrder) {
          for (String module : scc) {
            Integer idx = fastIndexOf.get(module);
            if (idx != null && wave[idx] && fastCode[idx] == null) {
              defineModuleAt(idx);
            }
          }
        }
      } finally {
        generatedPhase.close();
      }
      fillCafs();
      patchWaveProxies(wave);
      checkFormalArity();
      CafRegistry.commitLinkStage();
    } catch (Throwable t) {
      CafRegistry.abortLinkStageIfActive();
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
      throw new IllegalStateException("REFUSED: lazy wave materialization failed", t);
    } finally {
      currentWaveBits = null;
      inLinkWave = false;
    }
    CafBootstrap.flushPendingSeals();
    return instances.size() - before;
  }

  /**
   * Wave 33E-P2: like {@link #materializeWave(String)} but by integer
   * index (proxy entry path, no name hash).
   */
  synchronized int materializeWaveByIndex(int targetIdx)
      throws Refused, Loader.Rejected, Json.Refused {
    if (targetIdx < 0 || targetIdx >= fastTable.size()) {
      throw refused("lazy wave: module index out of range: ", targetIdx);
    }
    if (fastCode[targetIdx] != null) {
      return 0;
    }
    return materializeWave(fastTable.get(targetIdx));
  }

  /**
   * Wave 33E-P2: close a module set under every edge the wave's define
   * and fill can observe, to fixpoint: the members' whole SCCs
   * (defining or filling one member requires every intra-SCC sibling),
   * extra-SCC import deps (only for shape-absent modules, whose imports
   * stay eager; v3 modules resolve imports through lazy proxies), every
   * fill edge whose owner cannot lazy-resolve (shapeless or mis-shaped
   * CAF/closure/static-arg references fail-safe back to eager), every
   * eager static-owner edge, and every static-definition argument owner
   * for groups homed inside the set or homed nowhere (FUNC/CAF args name
   * their owner directly; STATIC args name a key whose defining home must
   * join; null-home groups build in every wave, so their keys need no
   * edge but their FUNC/CAF arg owners do). Shaped modules never expand
   * their intra-SCC siblings: same-wave imports resolve directly in the
   * fill and deferred ones install exact proxies. Already-defined
   * modules contribute no edges (their own wave already closed them) and
   * stay marked only if the caller marked them.
   */
  private void closeWaveSet(boolean[] bits) throws Refused {
    // Wave 33G: per-module eager-static-owner cache for this closure run.
    Map<Integer, Set<String>> eagerStaticOwners = new HashMap<>();
    Deque<Integer> work = new ArrayDeque<>();
    for (int i = 0; i < bits.length; i++) {
      if (bits[i]) {
        work.push(i);
      }
    }
    boolean progress = true;
    while (progress) {
      progress = false;
      while (!work.isEmpty()) {
        int i = work.pop();
        if (fastCode[i] != null) {
          continue;
        }
        if (!bits[i]) {
          bits[i] = true;
          progress = true;
        }
        // Wave 33G: the legacy SCC expansion runs only for
        // shape-absent (v1/v2) modules. Shaped modules stay
        // module-granular: same-wave imports resolve directly in the
        // fill, deferred ones through exact lazy proxies.
        if (i >= fastImportShapes.size() || fastImportShapes.get(i) == null) {
          for (int m : fastSccMembers.get(fastSccOf[i])) {
            if (!bits[m] && fastCode[m] == null) {
              bits[m] = true;
              work.push(m);
              progress = true;
            }
          }
        }
        Plan p = fastPlans[i];
        if (p == null) {
          throw refused("lazy wave: ", fastTable.get(i), " is not planned");
        }
        if (i >= fastImportShapes.size() || fastImportShapes.get(i) == null) {
          for (int depIdx : fastImportDepIdx[i]) {
            if (depIdx >= 0 && !bits[depIdx] && fastCode[depIdx] == null) {
              bits[depIdx] = true;
              work.push(depIdx);
              progress = true;
            }
          }
        } else {
          // Wave 33G: shaped modules add no eager import edge — unless
          // the slot cannot build an exact proxy (missing or mis-kinded
          // shape), in which case the owner fail-safes into the wave so
          // no wave ever fails or refuses for it.
          List<WiredImage.ImportShape> shapes = fastImportShapes.get(i);
          int[] depIdxs = i < fastImportDepIdx.length ? fastImportDepIdx[i] : new int[0];
          for (int j = 0; j < depIdxs.length; j++) {
            int depIdx = depIdxs[j];
            if (depIdx < 0 || bits[depIdx] || fastCode[depIdx] != null) {
              continue;
            }
            WiredImage.ImportShape sh =
                shapes == null || j >= shapes.size() ? null : shapes.get(j);
            if (!lazyFillUsable(sh, Abi.FUNCTION, 1)
                && pushWaveBit(bits, work, fastTable.get(depIdx))) {
              progress = true;
            }
          }
        }
        for (CafFill f : p.cafFills()) {
          // Wave 33F: a shaped deferred owner allocates the demand cell
          // in the fill instead of joining the wave. Wave 33G: a
          // shapeless or mis-shaped edge fail-safes back to eager.
          if (!lazyFillUsable(f.shape(), Abi.THUNK, 0)
              && pushWaveBit(bits, work, f.module())) {
            progress = true;
          }
        }
        for (ClosureFunctionFill f : p.closureFunctions()) {
          // Wave 33F: a shaped deferred owner builds an exact lazy proxy
          // in the fill instead of joining the wave. Wave 33G: a
          // shapeless or mis-shaped edge fail-safes back to eager.
          if (!lazyFillUsable(f.shape(), Abi.FUNCTION, 1)
              && pushWaveBit(bits, work, f.owner())) {
            progress = true;
          }
        }
        for (ClosureCafFill c : p.closureCafs()) {
          // Wave 33F: a shaped deferred owner allocates the demand cell
          // in the fill instead of joining the wave. Wave 33G: a
          // shapeless or mis-shaped edge fail-safes back to eager.
          if (!lazyFillUsable(c.shape(), Abi.THUNK, 0)
              && pushWaveBit(bits, work, c.owner())) {
            progress = true;
          }
        }
        // Wave 33G: shape-absent modules keep every static-owner edge
        // (legacy). Shaped modules keep only eager edges (STATIC args
        // and unusable FUNC/CAF shapes); usable FUNC/CAF args resolve
        // through lazy proxies/cells at build time.
        boolean shapedOwners =
            i < fastImportShapes.size() && fastImportShapes.get(i) != null;
        Set<String> eagerOwners = shapedOwners
            ? eagerStaticOwners.computeIfAbsent(i, k -> computeEagerStaticOwners(k))
            : Set.of();
        for (String owner : p.staticOwners()) {
          if (!shapedOwners || eagerOwners.contains(owner)) {
            if (pushWaveBit(bits, work, owner)) {
              progress = true;
            }
          }
        }
        // Wave 33F: every static group home whose value this module's
        // statics slots use joins the wave, so the fill never observes a
        // null static slot.
        if (i < fastStaticUseHomes.length) {
          for (int home : fastStaticUseHomes[i]) {
            if (home >= 0 && home < fastTable.size()
                && pushWaveBit(bits, work, fastTable.get(home))) {
              progress = true;
            }
          }
        }
      }
      for (List<String> group : buildOrder) {
        if (group.isEmpty()) {
          continue;
        }
        String home = fastStaticHome.get(group.get(0));
        if (home != null && !waveBit(home, bits)) {
          continue;
        }
        for (String k : group) {
          StaticPlan def = staticPlans.get(k);
          if (def == null) {
            continue;
          }
          for (StaticArg a : def.args()) {
            if (a.flavor == StaticArg.FUNC || a.flavor == StaticArg.CAF) {
              // Wave 33F: a shaped deferred owner builds a lazy proxy/cell
              // at build time instead of joining the wave. Wave 33G: a
              // shapeless or mis-shaped edge fail-safes back to eager.
              int wantKind = a.flavor == StaticArg.FUNC ? Abi.FUNCTION : Abi.THUNK;
              int minArity = a.flavor == StaticArg.FUNC ? 1 : 0;
              if ((!lazyFillUsable(a.shape, wantKind, minArity) || eagerFillEdge(a.owner, a.shape))
                  && pushWaveBit(bits, work, a.owner)) {
                progress = true;
              }
            } else if (a.flavor == StaticArg.STATIC) {
              String argHome = fastStaticHome.get(a.key);
              if (argHome != null && pushWaveBit(bits, work, argHome)) {
                progress = true;
              }
            }
          }
        }
      }
    }
  }

  /**
   * Wave 33E-P2: mark one owner module for the wave set (skips null,
   * unplanned, already-marked, and already-defined owners).
   *
   * @return true when the set grew
   */
  private boolean pushWaveBit(boolean[] bits, Deque<Integer> work, String owner) {
    if (owner == null) {
      return false;
    }
    Integer idx = fastIndexOf.get(owner);
    if (idx == null || bits[idx] || fastCode[idx] != null) {
      return false;
    }
    bits[idx] = true;
    work.push(idx);
    return true;
  }

  private boolean waveBit(String module, boolean[] bits) {
    Integer idx = fastIndexOf.get(module);
    return idx != null && bits[idx];
  }

  /**
   * Wave 33E-P2: the transitive define+fill closure of one deferred
   * module (see {@link #closeWaveSet} for the edge set).
   */
  private boolean[] computeWave(int targetIdx) throws Refused {
    boolean[] wave = new boolean[fastTable.size()];
    wave[targetIdx] = true;
    closeWaveSet(wave);
    return wave;
  }

  /**
   * Wave 33E-P2: patch every installed proxy whose owner just
   * materialized (same body as {@link #patchLazyProxies(int)} over a
   * wave set; proxies targeting still-deferred owners keep forwarding
   * through their own first touch).
   */
  private void patchWaveProxies(boolean[] wave) throws Refused {
    for (int i = 0; i < wave.length; i++) {
      if (wave[i]) {
        patchLazyProxies(i);
      }
    }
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
    Set<String> deferred = deferredQualified();
    List<Binding> pending = new ArrayList<>(pendingAuxExtras);
    List<FastExtraLink> pendingFast = new ArrayList<>(pendingFastExtras);
    if (deferred.isEmpty() && pending.isEmpty() && pendingFast.isEmpty()) {
      return 0;
    }
    int before = definedShards.size();
    // W15-FIX2 P1: stage auxiliary exports locally; publish to MallocOps only
    // after formal-arity validation and CAF commit have succeeded, so a failed
    // batch publishes zero exports and keeps its pending roots.
    Map<String, Object> stagedExports = new java.util.LinkedHashMap<>();
    // Wave 33D: wave-time Info misses are defects, never cold shards.
    inLinkWave = true;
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
      // Wave 35D v2: plan-carried stashed extras join the full wave.
      for (FastExtraLink e : pendingFast) {
        stageOneFastExtra(e, stagedExports);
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
    } finally {
      inLinkWave = false;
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
    pendingFastExtras.removeAll(pendingFast);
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
    Set<String> deferred = deferredQualified();
    if (deferred.isEmpty() && pendingAuxExtras.isEmpty() && pendingFastExtras.isEmpty()) {
      return 0;
    }
    Set<String> exportOwners = new HashSet<>();
    for (Binding b : pendingAuxExtras) {
      if (deferred.contains(b.module()) && isForeignExportExtra(b)) {
        exportOwners.add(b.module());
      }
    }
    // Wave 35D v2: plan-carried stashed extras join the selective wave.
    for (FastExtraLink e : pendingFastExtras) {
      if (deferred.contains(e.module()) && isForeignExportFastExtra(e)) {
        exportOwners.add(e.module());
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
    List<FastExtraLink> pendingFast = new ArrayList<>();
    for (FastExtraLink e : pendingFastExtras) {
      if (selective.contains(e.module())) {
        pendingFast.add(e);
      }
    }
    int before = definedShards.size();
    Map<String, Object> stagedExports = new java.util.LinkedHashMap<>();
    // Wave 33D: wave-time Info misses are defects, never cold shards.
    inLinkWave = true;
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
      // Wave 35D v2: plan-carried stashed extras join the selective wave.
      for (FastExtraLink e : pendingFast) {
        stageOneFastExtra(e, stagedExports);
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
    } finally {
      inLinkWave = false;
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
    pendingFastExtras.removeAll(pendingFast);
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
  private void fillCafs() throws Refused, Loader.Rejected, Json.Refused {
    // Wave 33D: fast links walk the sorted module table by index (no
    // per-module map churn); every other path keeps the recorded walk.
    if (fastPlanActive && !fastTable.isEmpty()) {
      for (int idx = 0; idx < fastTable.size(); idx++) {
        if (fastCode[idx] == null) {
          // Deferred: statics arrays wait for the materialization wave.
          continue;
        }
        if (idx < fastFilled.length && fastFilled[idx]) {
          // Wave 33G: already filled by an earlier wave. Import arrays
          // still patch through patchWaveProxies and CAF slots still
          // share through the canonical registry resident, so the refill
          // is pure overhead — skip it.
          continue;
        }
        fillOneModule(qmidForModulePrefix(fastPlans[idx].modulePrefix(), fastTable.get(idx)), fastPlans[idx], fastSccOf[idx], fastImportTables[idx]);
        if (idx < fastFilled.length) {
          fastFilled[idx] = true;
        }
      }
    } else {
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
        fillOneModule(module, p, self, imports);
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
      // Wave 35D v2: fast-plan links resolve the home module from the
      // recorded plan (bindings stay empty when no manifest was parsed).
      // Wave 33D: an unplanned home (null) builds unconditionally, exactly
      // like the eager validating link (which never gates on a home); only
      // a home owned by a still-deferred module waits for the wave.
      // Unbuildable groups refuse fail-closed via the shared ownerInfo
      // path inside buildStatic.
      if (lazyEager != null) {
        String homeModule;
        if (fastPlanActive) {
          homeModule = fastStaticHome.get(group.get(0));
          // Wave 33D: an unplanned home (null) builds unconditionally,
          // exactly like the eager validating link (which never gates on
          // a home); only a home owned by a still-deferred module waits
          // for the wave. Unbuildable groups refuse fail-closed via the
          // shared ownerInfo path inside buildStatic.
          if (homeModule != null && !instances.containsKey(homeModule)) {
            continue;
          }
        } else {
          Binding home = bindings.get(group.get(0));
          homeModule = home == null ? null : home.module();
          if (homeModule == null || !instances.containsKey(homeModule)) {
            continue;
          }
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
          throw refused("link holder for ", prettyKey(m), " was not published to a constructor");
        }
      }
    }
  }

  /**
   * Wave 33D: fill one materialized module's deferred slots (extracted
   * from {@link #fillCafs} so the integer fast walk and the recorded
   * walk share one body). Intra-SCC imports resolve through {@link
   * #fastOwnerCode} — the fast tables on a fast link, {@link #instances}
   * otherwise (identical objects either way).
   */
  private void fillOneModule(String module, Plan p, int self, Info[] imports)
      throws Refused, Loader.Rejected, Json.Refused {
    int ownerIdx = fastPlanActive && !fastTable.isEmpty() ? fastIndexOf.getOrDefault(module, -1)
        : -1;
    for (int j = 0; j < p.importModules().length; j++) {
      if (ownerIdx >= 0) {
        // Wave 33E-P2: integer-indexed intra-SCC fill (no dep-name hash).
        // An unplanned dep refuses explicitly here (the old path faulted
        // with an NPE on the unboxed index).
        int depIdx = ownerIdx < fastImportDepIdx.length ? fastImportDepIdx[ownerIdx][j] : -1;
        if (depIdx < 0 && p.importModules()[j] != null) {
          throw refused("link: import ", p.importModules()[j], " of ", module
, " is not a planned module");
        }
        if (depIdx >= 0 && fastSccOf[depIdx] == self) {
          Code depCode = fastCode[depIdx];
          if (depCode != null) {
            // Defined (same wave: every member was defined before the
            // fill; earlier wave: already there) — resolve directly
            // with zero proxy allocation, intra- and extra-SCC alike.
            imports[j] = depCode.info(p.importLabels()[j]);
          } else if (imports[j] == null) {
            throw refused("link: intra-SCC import ", fastTable.get(depIdx), " of "
, module, " not defined before fill");
          }
          // Else the define installed a LazyImportProxy for a deferred
          // out-of-wave owner: keep it. It patches to the real entry
          // when the owner's wave materializes.
        }
        continue;
      }
      String dep = p.importModules()[j];
      if (dep == null) {
        continue;
      }
      // Fail closed on an import naming no planned module (the fast-plan
      // walk above refuses this shape explicitly; the old path faulted with
      // an unchecked NullPointerException on the unboxed index).
      Integer depScc = sccOf.get(dep);
      if (depScc == null) {
        throw refused("link: import ", dep, " of ", module, " is not a planned module");
      }
      if (depScc == self) {
        Code depCode = fastOwnerCode(dep);
        if (depCode == null) {
          throw refused(
              "link: intra-SCC import ", dep, " of ", module, " not defined before fill");
        }
        imports[j] = depCode.info(p.importLabels()[j]);
      }
    }
    for (CafFill f : p.cafFills()) {
      // Wave 33F: a deferred owner allocates the demand cell instead of
      // joining the wave; the recorded shape names it (fail-closed when
      // absent, which keeps shapeless images on the old eager closure).
      int dep = deferredOwner(f.module());
      p.statics()[f.index()] = dep >= 0
          ? lazyCafCell("static ", f.module(), dep, f.key(), f.label(), f.shape())
          : cafCell("static ", f.key(), f.module(), f.key(), f.label());
    }
    for (OwnCaf o : p.ownCafs()) {
      Object resident = cafCell("own CAF slot ", o.key(), module, o.key(), o.label());
      Object current = p.statics()[o.index()];
      if (current != resident) {
        throw refused("own CAF slot ", prettyKey(o.key()), " holds a second cell, not the registry resident");
      }
      p.statics()[o.index()] = resident;
    }
    for (ClosureFunctionFill f : p.closureFunctions()) {
      Object value = staticValues.get(f.key());
      if (value == null) {
        // Wave 33F: same deferred-owner proxy as CAF fills (the PAP keeps
        // forwarding through its proxy after the owner's wave, so no
        // patching is needed).
        int dep = deferredOwner(f.owner());
        value = dep >= 0
            ? Pap.ofFunction(lazyFuncProxy(dep, f.label(), f.shape(), "closure slot ", f.key()))
            : closureFunctionValue(f.owner(), f.key(), f.label());
        staticValues.put(f.key(), value);
      }
      p.statics()[f.index()] = value;
    }
    for (ClosureCafFill c : p.closureCafs()) {
      // OPT-14: parse the key text once (memoized); reuse for the
      // happy-path comparison and every refusal below.
      String ck = prettyCached(c.key());
      // Wave 33F: a deferred owner allocates the demand cell; the live
      // name/kind checks below only run for defined owners (the cell
      // re-checks them against the recorded shape when first forced).
      int dep = deferredOwner(c.owner());
      Object resident;
      if (dep >= 0) {
        resident = lazyCafCell("closure slot " + ck, c.owner(), dep, c.key(), c.label(),
            c.shape());
      } else {
        resident = closureCafResident("closure slot " + ck, c.owner(), c.key(), c.label(), ck);
      }
      if (c.owner().equals(module)) {
        Object current = p.statics()[c.index()];
        if (current != resident) {
          throw refused("own closure CAF slot ", prettyKey(c.key()), " holds a second cell, not the registry resident");
        }
      }
      p.statics()[c.index()] = resident;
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
  private void buildStatic(String key, Map<String, Thunk> holders)
      throws Refused, Loader.Rejected, Json.Refused {
    if (!builtStatics.add(key)) {
      throw refused("static ", prettyKey(key), " built twice");
    }
    StaticPlan n = staticPlans.get(key);
    List<Long> words = new ArrayList<>();
    List<Object> refs = new ArrayList<>();
    for (StaticArg a : n.args()) {
      switch (a.flavor) {
        case StaticArg.WORD -> words.add(a.word);
        case StaticArg.NULLARY -> refs.add(nullaryValue(a.key));
        case StaticArg.ADDR -> refs.add(addrValue(a.key));
        // Wave 33F: a shaped deferred owner builds an exact lazy
        // proxy/cell instead of joining the wave (shapeless edges stay
        // eager and demand-materialize through ownerInfo, as before).
        case StaticArg.FUNC -> {
          int dep = deferredOwner(a.owner);
          refs.add(dep >= 0 && a.shape != null
              ? Pap.ofFunction(lazyFuncProxy(dep, a.label, a.shape, "static " + prettyKey(key), a.key))
              : functionValue(key, a.owner, a.key, a.label));
        }
        case StaticArg.CAF -> {
          int dep = deferredOwner(a.owner);
          refs.add(dep >= 0 && a.shape != null
              ? lazyCafCell("static " + prettyKey(key), a.owner, dep, a.key, a.label, a.shape)
              : cafCell("static ", key, a.owner, a.key, a.label));
        }
        case StaticArg.STATIC -> {
          Object v = staticValues.get(a.key);
          if (v == null && holders != null) {
            v = holders.get(a.key);
          }
          if (v == null) {
            throw refused("static ", prettyKey(key), " refers to unbuilt static ", prettyKey(a.key));
          }
          refs.add(v);
        }
        case StaticArg.LABEL -> refs.add(labelValue(key, a.key, a.what));
        case StaticArg.NULL_ADDR -> refs.add(Addr.nullAddr());
        default -> throw refused("static ", prettyKey(key), " has an unknown argument flavor");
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
        fastPlanOf(s.module()).statics()[s.index()] = value;
      }
    }
  }

  /** The CAF registry key: the defining module plus the static key, exactly the bytes the constructor emits. */
  static String cafKey(String module, String key) {
    // Guest bytes are bare module + "." + symbol (CafBootstrap): strip the
    // internal unit qualifier so registry keys stay byte-identical.
    return moduleName(module) + "." + key;
  }

  /**
   * Exact-owner CAF registry key (unit-less alias refusal): {@link
   * #cafKey} is byte-identical to the guest CafBootstrap key, so the
   * owner unit reaches the registry only through the unit embedded in
   * the rendered binding key. When that key carries no unit (or a unit
   * other than the owner's) AND another unit carries the same bare
   * module in this link, two owners would share one registry key and
   * {@code putIfAbsent} would silently return the first unit's cell.
   * The existing guest ABI cannot represent the distinction (its key
   * is module + rendered symbol), so the ambiguous alias refuses
   * fail-closed instead of widening the ABI; single-unit unit-less
   * links and unit-carrying keys keep their exact legacy key.
   */
  private String exactCafKey(String ownerModule, String key) throws Refused {
    if (key == null) {
      return cafKey(ownerModule, key);
    }
    String embeddedUnit = null;
    try {
      Object parsed = Json.parse(key.getBytes(StandardCharsets.UTF_8), Json.MAX_MANIFEST_DEPTH);
      if (parsed instanceof Map<?, ?> idMap && idMap.get("unit") instanceof String u) {
        embeddedUnit = u;
      }
    } catch (Json.Refused | RuntimeException unparseable) {
      embeddedUnit = null;
    }
    String ownerUnit = unitName(ownerModule);
    if (embeddedUnit == null || !embeddedUnit.equals(ownerUnit)) {
      for (String q : plans.keySet()) {
        if (!q.equals(ownerModule)
            && moduleName(q).equals(moduleName(ownerModule))
            && !unitName(q).equals(ownerUnit)) {
          throw refused("CAF ", prettyKey(key), " in module ", ownerModule,
              " carries no exact unit identity but module ", moduleName(ownerModule),
              " is also carried by unit ", unitName(q),
              "; refusing ambiguous unit-less CAF alias");
        }
      }
      for (String q : manifests.keySet()) {
        if (!q.equals(ownerModule)
            && moduleName(q).equals(moduleName(ownerModule))
            && !unitName(q).equals(ownerUnit)) {
          throw refused("CAF ", prettyKey(key), " in module ", ownerModule,
              " carries no exact unit identity but module ", moduleName(ownerModule),
              " is also carried by unit ", unitName(q),
              "; refusing ambiguous unit-less CAF alias");
        }
      }
    }
    return cafKey(ownerModule, key);
  }

  /**
   * The registry cell for a CAF: the resident under the defining key, registering a fresh thunk only when absent.
   * The label must point at a THUNK info in the owner's code; anything else is the typed residual refusal.
   */
  private Object cafCell(String context, String ownerModule, String key, int label)
      throws Refused, Loader.Rejected, Json.Refused {
    Info info = deferredFaultThunkInfos.get(key);
    if (info == null) {
      info = ownerInfo(context, ownerModule, key, label);
    }
    if (info.kind != Abi.THUNK) {
      throw refused(context, " names CAF ", prettyCached(key), ", which labels a ", infoKindName(info.kind)
, " info, not a THUNK");
    }
    // OPT-14: reuse the resident cell when present so repeated slots for
    // the same CAF key never allocate a distinct thunk per fill.
    String rk = exactCafKey(ownerModule, key);
    Object resident = CafRegistry.lookup(rk);
    if (resident != null) {
      return resident;
    }
    return CafRegistry.RUNTIME.putIfAbsent(rk, Thunk.cafThunk(info));
  }

  private Object cafCell(String contextPrefix, String contextKey, String ownerModule, String key, int label)
      throws Refused, Loader.Rejected, Json.Refused {
    Info info = deferredFaultThunkInfos.get(key);
    if (info == null) {
      info = ownerInfo(contextPrefix, contextKey, ownerModule, key, label);
    }
    if (info.kind != Abi.THUNK) {
      throw refused(contextPrefix, prettyCached(contextKey), " names CAF ", prettyCached(key)
, ", which labels a ", infoKindName(info.kind), " info, not a THUNK");
    }
    // OPT-14: reuse the resident cell when present so repeated slots for
    // the same CAF key never allocate a distinct thunk per fill.
    String rk = exactCafKey(ownerModule, key);
    Object resident = CafRegistry.lookup(rk);
    if (resident != null) {
      return resident;
    }
    return CafRegistry.RUNTIME.putIfAbsent(rk, Thunk.cafThunk(info));
  }

  /** A function value for a static-constructor field: the owner's info wrapped as a PAP (XS-2). */
  private Object functionValue(String context, String ownerModule, String key, int label)
      throws Refused, Loader.Rejected, Json.Refused {
    Info info = deferredFaultInfos.get(key);
    if (info == null) {
      info = ownerInfo("static ", context, ownerModule, key, label);
    }
    if (info.kind != Abi.FUNCTION) {
      throw refused("static ", prettyKey(context), " names ", prettyKey(key), " as a function, but it labels a "
, infoKindName(info.kind), " info, not a FUNCTION");
    }
    return Pap.ofFunction(info);
  }

  /** A closure slot may expose only the exact, positive-arity function recorded for its binding identity. */
  private Object closureFunctionValue(String ownerModule, String key, int label)
      throws Refused, Loader.Rejected, Json.Refused {
    Info info = deferredFaultInfos.get(key);
    if (info == null) {
      info = ownerInfo("closure slot ", key, ownerModule, key, label);
    }
    String pk = prettyKey(key);
    if (!pk.equals(info.name)) {
      throw refused("closure slot ", pk, " label resolves to ", info.name);
    }
    if (info.kind != Abi.FUNCTION) {
      throw refused("closure slot ", pk, " labels a ", infoKindName(info.kind), " info, not a FUNCTION");
    }
    if (info.formalArity < 1) {
      throw refused("closure slot ", pk, " labels a function with formal arity ", info.formalArity);
    }
    return Pap.ofFunction(info);
  }

  /**
   * Wave 33D: integer-indexed plan lookup for the fast link ({@code
   * fastPlans}, no map hash); every other path reads {@link #plans}.
   */
  private Plan fastPlanOf(String module) {
    if (fastPlanActive && !fastTable.isEmpty()) {
      Integer idx = fastIndexOf.get(module);
      if (idx != null) {
        return fastPlans[idx];
      }
    }
    return plans.get(module);
  }

  /**
   * Wave 33D: integer-indexed owner lookup for the fast link ({@code
   * fastCode}, no map hash); every other path reads {@link #instances}.
   */
  private Code fastOwnerCode(String ownerModule) {
    if (fastPlanActive && !fastTable.isEmpty()) {
      Integer idx = fastIndexOf.get(ownerModule);
      if (idx != null) {
        return fastCode[idx];
      }
    }
    return instances.get(ownerModule);
  }

  /** The owner's info for a manifest label; a label the code does not have is a typed refusal, never unchecked. */
  private Info ownerInfo(String context, String ownerModule, String key, int label)
      throws Refused, Loader.Rejected, Json.Refused {
    Code owner = fastOwnerCode(ownerModule);
    if (owner == null) {
      // Wave 33D: a post-commit miss demand-materializes the deferred
      // owner (fail-closed in waves); the re-check refuses when still
      // missing, exactly as before.
      ensureFastMaterialized(ownerModule, context, key);
      owner = fastOwnerCode(ownerModule);
    }
    if (owner == null) {
      throw refused(
          context, " names ", prettyKey(key), ", whose owner ", ownerModule, " was never instantiated");
    }
    try {
      Info info = owner.info(label);
      if (info == null) {
        throw refused(context, " names ", prettyKey(key), ", which labels no info in ", ownerModule);
      }
      return info;
    } catch (RuntimeException e) {
      throw refused(context, " names ", prettyKey(key), ", which labels no info in ", ownerModule);
    }
  }

  private Info ownerInfo(String contextPrefix, String contextKey, String ownerModule, String key, int label)
      throws Refused, Loader.Rejected, Json.Refused {
    Code owner = fastOwnerCode(ownerModule);
    if (owner == null) {
      // Wave 33D: same demand path as the 4-arg overload.
      ensureFastMaterialized(ownerModule, contextPrefix + " " + prettyKey(contextKey), key);
      owner = fastOwnerCode(ownerModule);
    }
    if (owner == null) {
      throw refused(
          contextPrefix, prettyKey(contextKey), " names ", prettyKey(key), ", whose owner ", ownerModule
, " was never instantiated");
    }
    try {
      Info info = owner.info(label);
      if (info == null) {
        throw refused(
            contextPrefix, prettyKey(contextKey), " names ", prettyKey(key), ", which labels no info in "
, ownerModule);
      }
      return info;
    } catch (RuntimeException e) {
      throw refused(
          contextPrefix, prettyKey(contextKey), " names ", prettyKey(key), ", which labels no info in "
, ownerModule);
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
      throw refused("missing identity ", prettyKey(sk));
    }
    Object kind = target.entry().get("kind");
    if ("refused".equals(kind)) {
      if (!isDeferredZeroWidthRefusal(target.entry().get("refusal"))) {
        throw refused(
            "reachable binding ", pretty(target.entry().get("id")), " is refused: ", target.entry().get("refusal"));
      }
      // w274 deferred fault entry: CAF fill resolves via deferredFaultThunkInfos.
      deferredFaultInfo(sk, target);
      deferredFaultThunkInfo(sk, target);
      if (target.module().equals(module)) {
        ownCafs.add(new OwnCaf(index, sk, -1, null));
      } else {
        cafFills.add(new CafFill(index, target.module(), sk, -1, null));
      }
      return;
    }
    if (!"caf".equals(kind)) {
      throw refused("static ", prettyKey(sk), " is declared a CAF but ", target.module(), " binds it as ", kind);
    }
    int label = Json.num(target.entry().get("label"), "label");
    if (target.module().equals(module)) {
      ownCafs.add(new OwnCaf(index, sk, label, null));
    } else {
      cafFills.add(new CafFill(index, target.module(), sk, label, null));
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
            throw refused("cyclic top-level constructors: ", prettyKey(f.key));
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
        throw refused("static definition in module ", module, " is missing id");
      }
      String dk = key(staticDefIdRaw);
      if (map.put(dk, dm) != null) {
        throw refused("duplicate static definition ", prettyKey(dk));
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
      throw refused("missing identity ", prettyKey(k));
    }
    Map<String, Object> def = moduleStaticDefs(b.module()).get(k);
    if (def == null) {
      throw refused("reachable binding ", prettyKey(k), " is not a static constructor");
    }
    // D-182: a missing "con" must be Refused like any other malformed
    // static definition, never IllegalArgumentException from Json.render.
    Object conRaw = def.get("con");
    if (conRaw == null) {
      throw refused("static ", prettyKey(k), " is missing its constructor");
    }
    String conKey = key(conRaw);
    Info info = constructors.get(conKey);
    List<Object> reps = constructorReps.get(conKey);
    if (info == null || reps == null) {
      throw refused("static ", prettyKey(k), " names unknown constructor ", prettyKey(conKey));
    }
    List<Object> args = Json.arr(def.get("args"), "args");
    // C1: args length must match field_reps (undersized linked; oversized threw unchecked).
    if (args.size() != reps.size()) {
      throw refused("static ", prettyKey(k), " has ", args.size(), " args for ", reps.size(), " fields");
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
          throw refused("static ", prettyKey(k), " has a malformed null-addr marker");
        }
        if (!"addr".equals(repName)) {
          throw refused("static ", prettyKey(k), " puts a null address in a non-addr field");
        }
        resolved.add(StaticArg.target(StaticArg.NULL_ADDR, null, null, -1));
        continue;
      }
      if (am.containsKey("word")) {
        // C1: a word in a reference field was accepted and shifted ConN lanes.
        if (ref) {
          throw refused("static ", prettyKey(k), " puts a word in a reference field");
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
        // (the two LibdwDisabled finalizer labels plus the W252-09 &free
        // finalizerFree label); anything else, or a label in a value
        // field, is refused. D-090: the disabled stubs apply to function
        // labels only (matching Codegen.loadLabelLiteral); a recorded
        // data "what" routes to native resolution. Legacy manifests
        // record no "what" and keep the stub behavior.
        if (!ref) {
          throw refused("static ", prettyKey(k), " puts a label in a value field");
        }
        String name = Json.str(am.get("label"), "label");
        Object whatObj = am.get("what");
        String what = whatObj instanceof String s ? s : null;
        boolean isFunction = what == null || "function".equals(what);
        if ((!isFunction
                || (!"libdwPoolRelease".equals(name)
                    && !"backtraceFree".equals(name)
                    && !"free".equals(name)))
            && !(Boolean.getBoolean("ghcjvm.allowUserFfi")
                && !name.isEmpty()
                && !"enabled_capabilities".equals(name)
                && (isFunction || "data".equals(what)))) {
          throw refused("static ", prettyKey(k), " names unknown label ", name);
        }
        if (what != null && !"function".equals(what) && !"data".equals(what)) {
          throw refused("static ", prettyKey(k), " names unknown label ", name);
        }
        resolved.add(StaticArg.label(name, what));
        continue;
      }
      // D-182: a missing "static" reference must be Refused, never
      // IllegalArgumentException from Json.render(null).
      Object argStaticRaw = am.get("static");
      if (argStaticRaw == null) {
        throw refused("static ", prettyKey(k), " has an arg without a static reference");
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
          throw refused("static ", prettyKey(k), " refers to an unavailable static");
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
          if (!isDeferredZeroWidthRefusal(target.entry().get("refusal"))) {
            throw refused("reachable binding ", pretty(target.entry().get("id")), " is refused: "
, target.entry().get("refusal"));
          }
          // w274 deferred fault entry: buildStatic resolves via deferredFaultInfos.
          deferredFaultInfo(ak, target);
          deferredFaultThunkInfo(ak, target);
          owners.add(target.module());
          resolvedArg =
              StaticArg.target(StaticArg.FUNC, ak, target.module(), -1);
        } else {
          throw refused("static ", prettyKey(k), " names ", prettyKey(ak), " as a binding but "
, target.module(), " binds it as ", targetKind);
        }
      }
      if (!ref) {
        throw refused("static ", prettyKey(k), " puts a reference in a word field");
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
      throw refused("missing constructor ", prettyKey(k));
    }
    if (info.fieldCount() != 0) {
      throw refused("constructor ", prettyKey(k), " has ", info.fieldCount()
, " fields; a nullary value requires 0");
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
    if (rep == null) {
      // W295-p03: null rep is a typed refusal, not a raw NPE from switch.
      throw refused("representation ", "null");
    }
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
      default -> throw refused("representation ", rep);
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
    String[] triple = ipeTriple(cm);
    attachHeapInfoFromParts(info, triple[0], triple[1], triple[2]);
  }

  /**
   * Wave 35D v2: structured IPE identity of one constructor manifest map,
   * as {@code [unit, module, name]} with unparseable parts as "".
   */
  private static String[] ipeTriple(Map<String, Object> cm) {
    String unit = "";
    String module = "";
    String name = "";
    try {
      Map<String, Object> id = Json.obj(cm.get("id"), "id");
      unit = Json.str(id.get("unit"), "unit");
      module = Json.str(id.get("module"), "module");
      name = Json.str(id.get("name"), "name");
    } catch (IllegalStateException | Json.Refused ignored) {
      // Provenance unavailable; the deferred descriptor stands alone.
    }
    return new String[] {unit, module, name};
  }

  /**
   * Wave 35D v2: attach the deferred heap-info descriptor from explicit
   * parts (the fast-plan cold fork has no manifest map, only the recorded
   * triple). Geometry comes from the descriptor itself, exactly like the
   * manifest path; only the provenance strings are carried.
   */
  private static void attachHeapInfoFromParts(
      Info info, String ipeUnit, String ipeModule, String ipeName) {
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
    final String fUnit = ipeUnit == null || ipeUnit.isEmpty() ? null : ipeUnit;
    final String fModule = ipeModule == null || ipeModule.isEmpty() ? null : ipeModule;
    final String fName = ipeName == null || ipeName.isEmpty() ? null : ipeName;
    // Native con_desc identity (ghc-heap dataConNames): the explicit
    // fully-qualified pkg:Module.Name built only from a complete
    // manifest triple (unit, module, name all carried) that survives
    // the exact pinned parse round-trip (see conDescRoundTrips).
    // Stored at struct+16 of the constructor image (Note
    // [Constructor TNTC Surroundings] in StackDecodeItbl).
    if (fUnit == null || fModule == null || fName == null) {
      // Incomplete manifest identity: refuse descriptor publication
      // only. The link stands and heapInfo() stays unavailable; never
      // fall back to the Info-name derivation reserved for direct
      // synthetic StackDecodeItbl callers, and never invent a fake
      // unit — either would publish a colon-less descriptor the
      // pinned guest parse collapses to ([], [], input).
      return;
    }
    final String fConDesc = fUnit + ":" + fModule + "." + fName;
    if (!conDescRoundTrips(fUnit, fModule, fName)) {
      // Malformed identity (encodability alone admits colon-bearing
      // units/modules, lowercase-initial modules, and dotted upper
      // names whose pinned parse shifts a boundary): refuse the
      // descriptor only; the link stands.
      return;
    }
    // Eager malformed-descriptor refusal at attach (as the THUNK
    // path prevalidates): an empty/NUL-bearing/unencodable/overlong
    // explicit descriptor never installs the deferred supplier, so
    // no image is materialized and no registry entry is published
    // for it. The link stands; the descriptor stays unavailable.
    try {
      StackDecodeItbl.validateConstructorDescriptor(fConDesc);
    } catch (StackClone.CloneFailedException malformed) {
      return;
    }
    final int[] fOffsets = offsets;
    try {
      info.attachHeapInfoLazy(() -> {
        try {
          StackDecodeItbl.ImagePair image = StackDecodeItbl.imageForConstructor(
              info, ptrs, nonptrWords, zeroTag, nativeType, fConDesc);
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
   * Exact pinned {@code dataConNames} round-trip for one complete
   * manifest triple (ghc-heap {@code Utils.hsc} {@code parse}): split
   * the candidate {@code unit:module.name} at the first colon, then
   * consume dotted module segments while each segment starts with a
   * Haskell {@code isUpper} character ({@link CharPredTables#isUpper}:
   * uppercase or titlecase); the unconsumed remainder is the
   * occurrence name. Publishable only when that parse reproduces the
   * triple exactly — a colon-bearing unit or module, a
   * lowercase-initial or empty module segment, or a dotted uppercase
   * name shifts a boundary and is refused. Operator occurrence names
   * such as {@code :->.+} round-trip because their first character is
   * not upper, so consumption stops at the module/name dot; names
   * carrying a legitimate {@code #} are unaffected.
   */
  private static boolean conDescRoundTrips(String unit, String module, String name) {
    if (unit.indexOf(':') >= 0 || module.indexOf(':') >= 0) {
      return false;
    }
    // Check the original boundaries in one pass. Rebuilding every
    // suffix of a deeply qualified module would cost quadratic space.
    int start = 0;
    while (true) {
      if (start == module.length() || !CharPredTables.isUpper(module.codePointAt(start))) {
        return false;
      }
      int dot = module.indexOf('.', start);
      if (dot < 0) {
        break;
      }
      start = dot + 1;
    }
    return name.indexOf('.') < 0 || !CharPredTables.isUpper(name.codePointAt(0));
  }

  /**
   * GHC root-main identity in its own home-unit document (spec V3.2):
   * the manifest unit and the identity unit are the same valid home
   * unit (the default {@code main} or one named unit), the identity is
   * {@code :Main.main} in namespace {@code v} with no {@code ord}. A
   * manifest of any other unit carrying this identity is a fallback
   * copy, never the home declaration, so a cross-unit copy can neither
   * displace the true root nor satisfy {@link #findRoot}.
   */
  private static boolean rootMain(Map<String, Object> manifest, Map<String, Object> id) {
    Object manifestUnit = manifest.get("unit");
    return manifestUnit instanceof String unit
        && unit.equals(id.get("unit"))
        && JarMain.validHomeUnit(unit)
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
      throw refused("static address ", prettyKey(k), " is not reachable");
    }
    Binding b = bindings.get(k);
    if (b == null || !"addr".equals(b.entry().get("kind"))) {
      throw refused("static address ", prettyKey(k), " is not an addr binding");
    }
    Object raw = b.entry().get("bytes");
    if (!(raw instanceof String hex)) {
      throw refused("static address ", prettyKey(k), " has no bytes");
    }
    byte[] bytes;
    if ((hex.length() & 1) != 0 || !hex.equals(hex.toLowerCase(java.util.Locale.ROOT))) {
      throw refused("static address ", prettyKey(k), " has bytes that are not even-length lowercase hex");
    }
    try {
      bytes = HexFormat.of().parseHex(hex);
    } catch (IllegalArgumentException ex) {
      throw refused("static address ", prettyKey(k), " has bytes that are not even-length lowercase hex");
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
      // W252-09 finalizerFree row: the &free function label materializes
      // to the pinned finalizer address (no allowUserFfi needed), matching
      // Codegen.loadLabelLiteral.
      if ("free".equals(name)) {
        return MallocOps.finalizerFreeAddress();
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
    throw refused("static ", prettyKey(key), " names unknown label ", name);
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
      throw refused(
          "static ", prettyKey(key), " names unknown label ", name);
    }
  }

  private static long parseWord(String text) throws Refused {
    try {
      return Long.parseLong(text);
    } catch (NumberFormatException e) {
      throw refused("word ", text);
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
      throw refused("static ", prettyKey(staticKey), " word ", word, " is out of range for ", rep);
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
  /*
   * Note [Key Single-View Cache]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * `key` renders once per binding, constructor, static, and reachability
   * edge of a link; the legacy shape allocated one content-keyed view for
   * the probe plus a second one for the `putIfAbsent` on every miss. The
   * single view below serves both operations with identical equality, so
   * hits, misses, hostile-map fallbacks, and cached renders are unchanged
   * while the miss path allocates one view instead of two.
   */
  private String key(Object id) throws Refused {
    if (id instanceof Map<?, ?> m) {
      // (See Note [Key Single-View Cache].)
      MapKeyView view = new MapKeyView(m);
      try {
        String hit = keyCache.get(view);
        if (hit != null) {
          return hit;
        }
      } catch (RuntimeException ignored) {
        // Hostile map view: fall through to the exact legacy render path.
      }
      String rendered = renderKey(id);
      try {
        keyCache.putIfAbsent(view, rendered);
      } catch (RuntimeException ignored) {
        // Same: the render above already carries the verdict.
      }
      return rendered;
    }
    return renderKey(id);
  }

  private static String renderKey(Object id) throws Refused {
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
