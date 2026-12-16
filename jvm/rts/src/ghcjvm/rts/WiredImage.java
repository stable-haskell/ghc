// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.ByteArrayInputStream;
import java.io.ByteArrayOutputStream;
import java.io.DataInputStream;
import java.io.DataOutputStream;
import java.io.EOFException;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Wave 35C build-time pre-linked boot wiring (cold-e2e plateau breaker).
 *
 * <p>A wired image ({@code META-INF/ghcjvm/wired-image.bin}) is emitted after
 * a successful link from the linker's own verified state (Tarjan SCC order,
 * per-module SHA-256 digests of the exact class and link-manifest bytes, and
 * pre-resolved integer import-wiring indices). On later cold starts the
 * linker reads it back and:
 *
 * <ul>
 *   <li>refuses a structurally corrupt image (bad magic, version, count, or
 *   trailing bytes) with {@link Linker.Refused} — never a silent fallback;
 *   </li>
 *   <li>verifies every reached module's class and manifest bytes against the
 *   recorded digests BEFORE {@link Loader#check} / {@link Loader#defineClass}
 *   runs, so tampered bytes refuse even when they would still verify;</li>
 *   <li>resolves import targets through the pre-resolved integer indices and
 *   cross-checks them against the manifest bindings (any divergence refuses);
 *   </li>
 *   <li>allows {@link Linker} to reuse pre-verified boot classes already
 *   defined by the application loader (shared Leyden {@code -XX:AOTCache}
 *   launches) instead of {@code defineClass}-ing ~200 boot modules from
 *   {@code byte[]} on every fork, while still running {@link Loader#check}
 *   on the exact parent bytes and keeping per-link {@link Code} instance
 *   isolation.</li>
 * </ul>
 *
 * <p>Absent image: legacy link path, byte-identical behavior. Present but
 * corrupt, version-skewed, or digest-mismatching: loud refusal, never a
 * silent downgrade that could mask tampering.
 */
public final class WiredImage {
  private WiredImage() {}

  /** Jar entry carrying the pre-linked boot wiring. */
  static final String ENTRY = "META-INF/ghcjvm/wired-image.bin";

  /**
   * Wave 35D build-time pre-link emitter (packaging): {@code java -cp
   * &lt;rts.jar&gt; ghcjvm.rts.WiredImage &lt;program.jar&gt;
   * &lt;out.bin&gt;}. Reads the recorded {@code
   * META-INF/ghcjvm/entry.json} root from the program jar, links it with
   * the FFI-superset polarity (so the emitted table covers every module
   * a native-profile runtime can reach), and writes the deterministic
   * wired image for the packager to store at {@link #ENTRY}. Nothing is
   * run; diagnostics go to stderr. Exits 0 on success, 2 on usage, 3 on
   * link refusal, 5 on load failure (the {@link Abi} launcher contract).
   */
  public static void main(String[] argv) {
    System.exit(emitMain(argv));
  }

  /** Package-visible emitter entry (test seam: returns the status). */
  static int emitMain(String[] argv) {
    if (argv == null || argv.length != 2 || argv[0] == null || argv[0].isEmpty()
        || argv[1] == null || argv[1].isEmpty()) {
      System.err.println("ghc-jvm: usage: WiredImage <program.jar> <out.bin>");
      return Abi.EXIT_USAGE;
    }
    return emit(argv[0], argv[1]);
  }

  /**
   * Emit the wired image for {@code jarPath}'s recorded root into {@code
   * outPath}. The FFI-superset polarity ({@code ghcjvm.allowUserFfi})
   * is forced on so the table covers the native-profile runtime's
   * foreign-export and exception-CAF roots; pure-profile runtimes reach
   * a subset and never miss.
   */
  static int emit(String jarPath, String outPath) {
    System.setProperty("ghcjvm.allowUserFfi", "true");
    try (Main.LazyJar lazy = Main.LazyJar.scan(jarPath)) {
      byte[] raw;
      try {
        raw = lazy.fetch(JarMain.ENTRY_RESOURCE);
      } catch (IOException e) {
        System.err.println("ghc-jvm: link refused: jar has no " + JarMain.ENTRY_RESOURCE);
        return Abi.EXIT_LINK;
      }
      // Reader tolerance mirrors JarMain: trailing ASCII whitespace is
      // stripped before the strict content validation below.
      int end = raw.length;
      while (end > 0
          && (raw[end - 1] == ' ' || raw[end - 1] == '\t'
              || raw[end - 1] == '\n' || raw[end - 1] == '\r')) {
        end--;
      }
      Map<String, Object> record;
      try {
        record = Json.obj(Json.parsePrefix(raw, end), "entry.json");
      } catch (Json.Refused e) {
        System.err.println("ghc-jvm: link refused: entry.json: " + e.getMessage());
        return Abi.EXIT_LINK;
      }
      String refusal = JarMain.checkEntryRecord(record);
      if (refusal != null) {
        System.err.println("ghc-jvm: link refused: entry.json: " + refusal);
        return Abi.EXIT_LINK;
      }
      String declaringModule = (String) record.get("declaring_module");
      @SuppressWarnings("unchecked")
      Map<String, Object> rootId = (Map<String, Object>) record.get("entry");
      Linker linker;
      try {
        linker = new Linker(lazy);
      } catch (Linker.Refused e) {
        System.err.println("ghc-jvm: link refused: " + e.getMessage());
        return Abi.EXIT_LINK;
      } catch (Json.Refused e) {
        System.err.println("ghc-jvm: load failed: " + e.getMessage());
        return Abi.EXIT_LOAD;
      }
      try {
        linker.linkRoot(rootId, declaringModule, 1, List.of(), List.of("lifted"));
      } catch (Linker.Refused e) {
        System.err.println("ghc-jvm: link refused: " + e.getMessage());
        return Abi.EXIT_LINK;
      } catch (Loader.Rejected | Json.Refused e) {
        System.err.println("ghc-jvm: load failed: " + e.getMessage());
        return Abi.EXIT_LOAD;
      } catch (LinkageError e) {
        System.err.println("ghc-jvm: load failed: " + e);
        return Abi.EXIT_LOAD;
      } catch (StackOverflowError e) {
        System.err.println("ghc-jvm: load failed: host StackOverflowError while linking");
        return Abi.EXIT_LOAD;
      } catch (RuntimeException e) {
        System.err.println("ghc-jvm: load failed: " + e);
        return Abi.EXIT_LOAD;
      }
      byte[] image;
      try {
        image = linker.emitWiredImage();
      } catch (Linker.Refused e) {
        System.err.println("ghc-jvm: link refused: " + e.getMessage());
        return Abi.EXIT_LINK;
      }
      try {
        Files.write(Path.of(outPath), image);
      } catch (IOException | RuntimeException e) {
        System.err.println("ghc-jvm: load failed: cannot write " + outPath + ": " + e.getMessage());
        return Abi.EXIT_LOAD;
      }
      return Abi.EXIT_OK;
    } catch (IOException e) {
      System.err.println("ghc-jvm: load failed: " + e.getMessage());
      return Abi.EXIT_LOAD;
    } catch (RuntimeException e) {
      System.err.println("ghc-jvm: load failed: " + e);
      return Abi.EXIT_LOAD;
    }
  }

  /** Wire magic: {@code GHCJWIMG}. */
  private static final long MAGIC = 0x4748434A57494D47L;

  /**
   * Newest image version this runtime emits (v2 adds the pre-planned
   * {@code linkRoot} execution plan after the per-module rows, so cold
   * forks skip {@code .link.json} inflation and {@code Json.parse}
   * entirely; v3 adds per-import-slot {@code Info} shapes so lazy
   * import proxies carry exact descriptors; v4 adds per-fill and
   * per-static-arg {@code Info} shapes so deferred {@code FUNC}
   * references build exact lazy proxies (instead of pulling their owners
   * into the wave) and deferred {@code CAF} references allocate
   * demand-materializing cells, and stops carrying the plan static-owner
   * list (superseded by derived static-use homes). The parser still reads
   * v1 (rows only, legacy link path), v2 (no shapes: imports stay eager),
   * v3 (no fill shapes: static/CAF edges stay eager), and v4. v5 stamps the
   * {@link #REPLAY_EPOCH} after the version: digest agreement alone proves
   * consistency, not freshness, so a fast-plan replay binds the emitting
   * link-manifest schema epoch it was recorded under.
   */
  private static final int VERSION = 5;

  /** Oldest image version this runtime reads (v1: rows only). */
  private static final int MIN_VERSION = 1;

  /**
   * Link-schema epoch a fast-plan replay must carry (bumped from the
   * implicit 0 absent on pre-v5 images): {@code 1} binds replay to
   * post-v3 {@code ghc-jvm-link} manifests whose forwarding evidence the
   * validating link checked; {@code 2} additionally binds replay to
   * emissions that recorded the scoped exception-renderer root in the
   * extras (annot280), so an epoch-1 image — whose plan may lack that
   * extra entirely — can never fast-replay into a session without it.
   * The on-wire formation is unchanged apart from this stamp: stale
   * epochs still parse for the validating legacy path, but
   * {@code Linker.verifyFastRows} refuses them before any replay, and
   * freshly emitted images always carry this epoch.
   */
  static final int REPLAY_EPOCH = 2;

  /**
   * Exact {@code Info} descriptor snapshot for one import slot, recorded
   * at emit time from the validating link's real {@code Info} (never
   * recomputed from reps). A lazy import proxy built from this shape is
   * field-identical to the real entry, so generic apply, PAP capture,
   * and reservation paths behave exactly as with the materialized owner.
   * Imports are always {@code FUNCTION} (the validating link enforces
   * it); any other recorded kind refuses at proxy build time.
   */
  public static final class ImportShape {
    /** Entry name (error messages, stack traces). */
    public final String name;
    /** {@code Info} kind (always {@code Abi.FUNCTION} for imports). */
    public final int kind;
    public final int wordArgs;
    public final int refArgs;
    public final int formalArity;
    public final int wordSlots;
    public final int refSlots;

    public ImportShape(String name, int kind, int wordArgs, int refArgs,
        int formalArity, int wordSlots, int refSlots) {
      this.name = name;
      this.kind = kind;
      this.wordArgs = wordArgs;
      this.refArgs = refArgs;
      this.formalArity = formalArity;
      this.wordSlots = wordSlots;
      this.refSlots = refSlots;
    }
  }

  /** One pre-linked module row. */
  public static final class Row {
    /** Manifest module name (also the module-table key). */
    public final String module;
    /** Internal class name ({@code hs/unit/Mod}). */
    public final String className;
    /** SHA-256 of the exact class bytes the link verified. */
    public final byte[] classSha;
    /** SHA-256 of the exact {@code .link.json} bytes the link parsed. */
    public final byte[] linkJsonSha;
    /**
     * Per-import-slot target module-table indices ({@code -1} for a null
     * intra-SCC-blind slot), in manifest import order.
     */
    public final int[] importTargets;
    /** Per-import-slot labels, in manifest import order. */
    public final int[] importLabels;
    /**
     * Per-import-slot exact {@code Info} shapes, in manifest import order
     * (v3 only; {@code null} entries mark shape-absent slots whose imports
     * stay eager). Older images carry no list (v1/v2 parse as all-absent).
     */
    public final List<ImportShape> importShapes;
    /** Companion suffixes ({@code "$Con_w4r4"}) with their SHA-256 digests. */
    public final List<String> companionSuffixes;
    /** Companion digests parallel to {@link #companionSuffixes}. */
    public final List<byte[]> companionShas;

    Row(String module, String className, byte[] classSha, byte[] linkJsonSha,
        int[] importTargets, int[] importLabels, List<ImportShape> importShapes,
        List<String> companionSuffixes, List<byte[]> companionShas) {
      this.module = module;
      this.className = className;
      this.classSha = classSha;
      this.linkJsonSha = linkJsonSha;
      this.importTargets = importTargets;
      this.importLabels = importLabels;
      this.importShapes = importShapes == null ? null : parsedView(importShapes);
      this.companionSuffixes = parsedView(companionSuffixes);
      this.companionShas = parsedView(companionShas);
    }
  }

  /*
   * Note [Cold-Start Wired Module Index]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The cold link cross-checks every reached module's manifest-resolved
   * imports against the wired integer wiring (`Linker.checkWiredImports`,
   * one lookup per import slot). A linear `List.indexOf` there costs one
   * string scan per slot (quadratic in the module count for a wide boot
   * closure). The image therefore carries a module-name to table-index
   * map built once at parse: `indexOf` is O(1) for arbitrary module
   * names (no workload-name, symbol, or constant special-casing), returns -1
   * for absent modules exactly like the scan (first occurrence wins;
   * the parser refuses duplicate modules, so the two agree), and every
   * refusal stays fail-closed.
   */

  /*
   * Note [Cold-Start Parse Views]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Every cold fork parses the whole wired image (module table, rows,
   * per-module fast plans) before any Haskell runs, so the parse owns a
   * visible slice of the fixed ~300-700ms startup budget. The parse
   * builds every collection it hands to `Row`/`Image`/`FastPlan` locally
   * (fresh `ArrayList`/`LinkedHashMap` instances that die when `parse`
   * returns; the only constructors are `parse`, `readFastPlan`, and
   * `readFastModule`, and no caller retains the inputs), and every
   * element is non-null by construction (strings come from `readUTF`,
   * which never returns null, and pass the explicit emptiness refusals;
   * digests and index arrays are freshly allocated; the nullable
   * per-slot shape entries keep the pre-existing wrapping, which already
   * tolerates nulls). The constructors therefore share the parse-owned
   * collections through unmodifiable views (`parsedView`) instead of
   * re-copying each table once per fork (`List.copyOf`/`Map.copyOf`
   * rehash and re-array every row, plan, and module list). The views
   * stay unmodifiable exactly as before, iteration order is unchanged
   * (`modules` is sorted before the view is taken; the row and path maps
   * are only ever queried by key afterwards), and every structural
   * refusal still fires in the parser before any view is shared.
   */

  /** Share a parse-owned list through an unmodifiable view (See Note [Cold-Start Parse Views]). */
  private static <T> List<T> parsedView(List<T> fresh) {
    return java.util.Collections.unmodifiableList(fresh);
  }

  /** Share a parse-owned map through an unmodifiable view (See Note [Cold-Start Parse Views]). */
  private static <K, V> Map<K, V> parsedView(Map<K, V> fresh) {
    return java.util.Collections.unmodifiableMap(fresh);
  }

  /** Parsed image: module table (sorted, deterministic) plus rows. */
  public static final class Image {
    private final List<String> modules;
    private final Map<String, Row> rows;
    private final Map<String, String> linkJsonPaths;
    private final FastPlan fastPlan;
    private final boolean foreignExports;
    /** Recorded replay epoch (0 on pre-v5 images, which carry none). */
    private final int replayEpoch;
    /** Module-name to table-index map (See Note [Cold-Start Wired Module Index]). */
    private final Map<String, Integer> index;

    Image(List<String> modules, Map<String, Row> rows) {
      this(modules, rows, Map.of(), null, false);
    }

    Image(List<String> modules, Map<String, Row> rows,
        Map<String, String> linkJsonPaths, FastPlan fastPlan, boolean foreignExports) {
      this(modules, rows, linkJsonPaths, fastPlan, foreignExports, 0);
    }

    Image(List<String> modules, Map<String, Row> rows,
        Map<String, String> linkJsonPaths, FastPlan fastPlan, boolean foreignExports,
        int replayEpoch) {
      this.modules = parsedView(modules);
      this.rows = parsedView(rows);
      this.linkJsonPaths = parsedView(linkJsonPaths);
      this.fastPlan = fastPlan;
      this.foreignExports = foreignExports;
      this.replayEpoch = replayEpoch;
      Map<String, Integer> at = new java.util.HashMap<>(Math.max(16, modules.size() * 2));
      for (int i = 0; i < modules.size(); i++) {
        at.putIfAbsent(modules.get(i), i);
      }
      this.index = parsedView(at);
    }

    /** Sorted module table. */
    public List<String> modules() {
      return modules;
    }

    /** Row for {@code module}, or null when the module is not wired. */
    public Row row(String module) {
      return rows.get(module);
    }

    /** Module-table index of {@code module}, or -1 when absent. (See Note [Cold-Start Wired Module Index].) */
    public int indexOf(String module) {
      Integer at = index.get(module);
      return at == null ? -1 : at.intValue();
    }

    /** Module-table entry at {@code index} (bounds-checked, never null). */
    public String moduleAt(int index) throws Linker.Refused {
      if (index < 0 || index >= modules.size()) {
        throw failModuleIndex(index);
      }
      return modules.get(index);
    }

    /**
     * Cold out-of-range refusal, outlined (See Note [B3 RTS Stack-Ops Inline Budget]): the hot
     * table lookup keeps only the bounds check, with a byte-identical diagnostic.
     */
    private static Linker.Refused failModuleIndex(int index) {
      return new Linker.Refused("wired-image: module index out of range: " + index);
    }

    /**
     * Manifest entry path for {@code module} (v2 only, e.g. {@code
     * hs/main/Main.link.json}), or null when the image predates paths.
     * Callers use it to locate the manifest bytes (or the shared
     * boot-digest entry) without a manifest parse.
     */
    public String linkJsonPath(String module) {
      return linkJsonPaths.get(module);
    }

    /** True when the image carries a pre-computed {@code linkRoot} plan. */
    public boolean hasFastPlan() {
      return fastPlan != null;
    }

    /** True when the emitting link saw foreign-export roots (v2 only). */
    public boolean hasForeignExports() {
      return foreignExports;
    }

    /** The pre-computed plan, or null for plan-less images. */
    public FastPlan fastPlan() {
      return fastPlan;
    }

    /** Recorded replay epoch (0 when the image predates epoch stamps). */
    int replayEpoch() {
      return replayEpoch;
    }
  }

  /**
   * Wave 35D v2 pre-planned {@code linkRoot} execution data.
   *
   * <p>Recorded by {@link Linker#emitWiredImage} after a successful
   * validating {@code linkRoot}: the exact link state the cold fork needs
   * to define, fill, and publish every module without inflating or
   * parsing a single {@code .link.json}. All module references are
   * table indices; all binding/static/constructor keys are the exact
   * rendered key strings the validating link used, so the cold fork
   * rebuilds identical plans, CAF fills, static constructors, import
   * directs, and auxiliary extras from digest-verified bytes alone.
   */
  public static final class FastCon {
    /** Canonical constructor key (the validating link's map key). */
    public final String conKey;
    /** Descriptor name ({@code Info.name}, e.g. {@code A.Nul}). */
    public final String pretty;
    /** Manifest tag (1-based). */
    public final int tag;
    /** Manifest {@code field_reps} strings (lane geometry + semantics). */
    public final List<String> sem;
    /** IPE provenance unit (possibly empty). */
    public final String ipeUnit;
    /** IPE provenance module (possibly empty). */
    public final String ipeModule;
    /** IPE provenance name (possibly empty). */
    public final String ipeName;

    public FastCon(String conKey, String pretty, int tag, List<String> sem,
        String ipeUnit, String ipeModule, String ipeName) {
      this.conKey = conKey;
      this.pretty = pretty;
      this.tag = tag;
      this.sem = parsedView(sem);
      this.ipeUnit = ipeUnit == null ? "" : ipeUnit;
      this.ipeModule = ipeModule == null ? "" : ipeModule;
      this.ipeName = ipeName == null ? "" : ipeName;
    }
  }

  /** One manifest {@code statics} slot: deferred (null) or immediate. */
  public static final class FastStatic {
    /** Deferred/null slot: filled by {@code fillCafs}, never immediate. */
    public static final int DEFERRED = 0;
    /** Immediate static address: {@link #key} is the addr binding key. */
    public static final int ADDR = 1;
    /** Immediate nullary constructor: {@link #key} is the constructor key. */
    public static final int NULLARY = 2;

    public final int flavor;
    /** Slot key (addr binding key, or constructor key for nullary). */
    public final String key;
    /** Raw address bytes (ADDR only, null otherwise). */
    public final byte[] addrBytes;

    public FastStatic(int flavor, String key, byte[] addrBytes) {
      this.flavor = flavor;
      this.key = key == null ? "" : key;
      this.addrBytes = addrBytes == null ? null : addrBytes.clone();
    }
  }

  /** One deferred fill: statics slot fed from another module's instance. */
  public static final class FastFill {
    /** Statics slot index in the owning module. */
    public final int slot;
    /** Binding key. */
    public final String key;
    /** Manifest label in the owner. */
    public final int label;
    /** Owner module-table index. */
    public final int owner;
    /**
     * Exact {@code Info} shape recorded from the validating link's live
     * entry (v4 only; null on older images). Deferred {@code FUNCTION}
     * fills build exact lazy proxies from it; deferred {@code THUNK}
     * fills name the demand cell from it. A null shape keeps the owner
     * in the wave (the v3 eager behavior).
     */
    public final ImportShape shape;

    public FastFill(int slot, String key, int label, int owner, ImportShape shape) {
      this.slot = slot;
      this.key = key;
      this.label = label;
      this.owner = owner;
      this.shape = shape;
    }
  }

  /** One validated static-constructor argument (field order). */
  public static final class FastArg {
    public static final int WORD = 0;
    public static final int NULLARY = 1;
    public static final int ADDR = 2;
    public static final int FUNC = 3;
    public static final int CAF = 4;
    public static final int STATIC = 5;
    public static final int LABEL = 6;
    public static final int NULL_ADDR = 7;

    public final int flavor;
    public final long word;
    /** Reference key (constructor/addr/binding/static key per flavor). */
    public final String key;
    /** Owner module-table index (FUNC/CAF/STATIC, -1 otherwise). */
    public final int owner;
    /** Manifest label (FUNC/CAF, -1 otherwise). */
    public final int label;
    /** Label literal name (LABEL only). */
    public final String name;
    /** Label literal discriminator ({@code function}/{@code data}, LABEL only). */
    public final String what;
    /** Raw address bytes (ADDR only). */
    public final byte[] addrBytes;
    /**
     * Exact {@code Info} shape for FUNC/CAF args (v4 only; null on older
     * images and every other flavor). Deferred owners build exact lazy
     * proxies/cells from it; a null shape keeps the owner in the wave.
     */
    public final ImportShape shape;

    public FastArg(int flavor, long word, String key, int owner, int label,
        String name, String what, byte[] addrBytes, ImportShape shape) {
      this.flavor = flavor;
      this.word = word;
      this.key = key == null ? "" : key;
      this.owner = owner;
      this.label = label;
      this.name = name == null ? "" : name;
      this.what = what;
      this.addrBytes = addrBytes == null ? null : addrBytes.clone();
      this.shape = shape;
    }
  }

  /** One validated static definition. */
  public static final class FastStaticDef {
    /** Static binding key. */
    public final String staticKey;
    /** Constructor key. */
    public final String conKey;
    /** Arguments in field order. */
    public final List<FastArg> args;

    public FastStaticDef(String staticKey, String conKey, List<FastArg> args) {
      this.staticKey = staticKey;
      this.conKey = conKey;
      this.args = parsedView(args);
    }
  }

  /** Per-module plan data (module-table order). */
  public static final class FastModule {
    public final String modulePrefix;
    public final List<FastCon> constructors;
    /** Statics slots in manifest order. */
    public final List<FastStatic> statics;
    public final List<FastFill> cafFills;
    public final List<FastFill> ownCafs;
    public final List<FastFill> closureFunctions;
    public final List<FastFill> closureCafs;
    /**
     * Static-owner module-table indices (v3 and older images only; v4
     * emits this empty — the wave closure derives static-use homes from
     * the slot lists instead, and deferred function/CAF references
     * resolve through lazy proxies/cells).
     */
    public final List<Integer> staticOwners;

    public FastModule(String modulePrefix, List<FastCon> constructors,
        List<FastStatic> statics, List<FastFill> cafFills, List<FastFill> ownCafs,
        List<FastFill> closureFunctions, List<FastFill> closureCafs,
        List<Integer> staticOwners) {
      this.modulePrefix = modulePrefix;
      this.constructors = parsedView(constructors);
      this.statics = parsedView(statics);
      this.cafFills = parsedView(cafFills);
      this.ownCafs = parsedView(ownCafs);
      this.closureFunctions = parsedView(closureFunctions);
      this.closureCafs = parsedView(closureCafs);
      this.staticOwners = parsedView(staticOwners);
    }
  }

  /** One auxiliary extra root (exception CAF or foreign export). */
  public static final class FastExtra {
    /** Owner module-table index. */
    public final int module;
    /** Binding key. */
    public final String key;
    /** Manifest label. */
    public final int label;
    /** Binding kind ({@code caf} or {@code function}). */
    public final String kind;
    /** Binding name (foreign-export match). */
    public final String name;

    public FastExtra(int module, String key, int label, String kind, String name) {
      this.module = module;
      this.key = key;
      this.label = label;
      this.kind = kind;
      this.name = name;
    }
  }

  /** One import-direct publication (arity already checked at emit). */
  public static final class FastDirect {
    public final String unit;
    public final String module;
    public final String name;
    /** Owner module-table index. */
    public final int owner;
    /** Manifest label. */
    public final int label;
    /** Manifest arity. */
    public final int arity;

    public FastDirect(String unit, String module, String name, int owner, int label, int arity) {
      this.unit = unit;
      this.module = module;
      this.name = name;
      this.owner = owner;
      this.label = label;
      this.arity = arity;
    }
  }

  /** One static-constructor use site: owning module-table index and slot. */
  public static final class FastSlot {
    public final int module;
    public final int slot;

    public FastSlot(int module, int slot) {
      this.module = module;
      this.slot = slot;
    }
  }

  /** Every statics slot naming one static constructor, in slot order. */
  public static final class FastSlotList {
    public final String key;
    public final List<FastSlot> slots;

    public FastSlotList(String key, List<FastSlot> slots) {
      this.key = key;
      this.slots = parsedView(slots);
    }
  }

  /**
   * One dependency-first static build group with its home module index
   * ({@code -1} when the home module was never planned; the cold fork
   * then skips the group exactly like the validating link's lazy
   * home-materialized check).
   */
  public static final class FastBuildGroup {
    public final int home;
    public final List<String> keys;

    public FastBuildGroup(int home, List<String> keys) {
      this.home = home;
      this.keys = parsedView(keys);
    }
  }

  /** The v2 pre-computed {@code linkRoot} plan. */
  public static final class FastPlan {
    public final String rootDeclaringModule;
    public final String rootIdKey;
    public final boolean isCafRoot;
    public final int entryArity;
    public final List<String> entryArgReps;
    public final List<String> entryResultReps;
    public final int entryModule;
    public final int entryLabel;
    public final String entryKey;
    public final int secondModule;
    public final int secondLabel;
    /** Topological SCC order (module-table indices). */
    public final int[][] sccOrder;
    /** Per-module data in module-table order. */
    public final List<FastModule> modules;
    /** Static-constructor use sites by static key (sorted, deterministic). */
    public final List<FastSlotList> staticSlots;
    /** Dependency-first static build groups with home modules. */
    public final List<FastBuildGroup> buildOrder;
    /**
     * Every validated static definition by key (sorted, deterministic).
     * A definition's home module is where its binding is declared, which
     * is not necessarily a planned module, so definitions live here
     * rather than in the per-module records.
     */
    public final List<FastStaticDef> staticDefs;
    public final List<FastExtra> extras;
    public final List<FastDirect> directs;

    public FastPlan(String rootDeclaringModule, String rootIdKey, boolean isCafRoot,
        int entryArity, List<String> entryArgReps, List<String> entryResultReps,
        int entryModule, int entryLabel, String entryKey,
        int secondModule, int secondLabel,
        int[][] sccOrder, List<FastModule> modules,
        List<FastSlotList> staticSlots, List<FastBuildGroup> buildOrder,
        List<FastStaticDef> staticDefs, List<FastExtra> extras, List<FastDirect> directs) {
      this.rootDeclaringModule = rootDeclaringModule;
      this.rootIdKey = rootIdKey;
      this.isCafRoot = isCafRoot;
      this.entryArity = entryArity;
      this.entryArgReps = parsedView(entryArgReps);
      this.entryResultReps = parsedView(entryResultReps);
      this.entryModule = entryModule;
      this.entryLabel = entryLabel;
      this.entryKey = entryKey;
      this.secondModule = secondModule;
      this.secondLabel = secondLabel;
      int[][] order = new int[sccOrder.length][];
      for (int i = 0; i < order.length; i++) {
        order[i] = sccOrder[i].clone();
      }
      this.sccOrder = order;
      this.modules = parsedView(modules);
      this.staticSlots = parsedView(staticSlots);
      this.buildOrder = parsedView(buildOrder);
      this.staticDefs = parsedView(staticDefs);
      this.extras = parsedView(extras);
      this.directs = parsedView(directs);
    }
  }

  /**
   * Render an image. {@code rows} must be in sorted module order with
   * import targets already resolved to module-table indices. Deterministic:
   * the same link state renders byte-identical output. Renders the newest
   * version with no fast plan (for links without a recorded
   * {@code linkRoot} context).
   */
  static byte[] render(List<Row> rows) throws IOException {
    return render(rows, Map.of(), null, false);
  }

  /**
   * Render an image with Wave 35D v2 metadata. {@code linkJsonPaths} maps
   * every row module to its manifest entry path (required for v2 rows).
   * {@code plan} is the pre-computed {@code linkRoot} plan (null when the
   * emitting link was not a {@code linkRoot} run); {@code foreign} marks
   * images whose emitting link saw foreign-export roots (which take the
   * v1 manifest path at link time, so no plan bytes are recorded).
   */
  static byte[] render(List<Row> rows, Map<String, String> linkJsonPaths,
      FastPlan plan, boolean foreign) throws IOException {
    ByteArrayOutputStream buf = new ByteArrayOutputStream();
    try (DataOutputStream out = new DataOutputStream(buf)) {
      out.writeLong(MAGIC);
      out.writeShort(VERSION);
      out.writeInt(REPLAY_EPOCH);
      out.writeInt(rows.size());
      for (Row r : rows) {
        out.writeUTF(r.module);
        out.writeUTF(r.className);
        if (r.classSha.length != 32 || r.linkJsonSha.length != 32) {
          throw new IOException("wired-image: digest must be 32 bytes");
        }
        out.write(r.classSha);
        out.write(r.linkJsonSha);
        if (r.importTargets.length != r.importLabels.length) {
          throw new IOException("wired-image: import targets/labels length mismatch");
        }
        out.writeInt(r.importTargets.length);
        for (int i = 0; i < r.importTargets.length; i++) {
          out.writeInt(r.importTargets[i]);
          out.writeInt(r.importLabels[i]);
        }
        out.writeInt(r.companionSuffixes.size());
        for (int i = 0; i < r.companionSuffixes.size(); i++) {
          out.writeUTF(r.companionSuffixes.get(i));
          byte[] sha = r.companionShas.get(i);
          if (sha.length != 32) {
            throw new IOException("wired-image: companion digest must be 32 bytes");
          }
          out.write(sha);
        }
        // Plan-less v2 rows (links without a recorded linkRoot context)
        // carry no manifest path; the trusted shared-boot path then
        // declines and the link falls back to fetch-and-verify.
        String path = linkJsonPaths.get(r.module);
        if (path != null && path.isEmpty()) {
          throw new IOException("wired-image: missing manifest path for module " + r.module);
        }
        out.writeUTF(path == null ? "" : path);
        // Wave 33E-P2 v3: per-import-slot exact shapes (absent slots stay
        // eager at link time). Aligned with importTargets by slot.
        if (r.importShapes == null || r.importShapes.size() != r.importTargets.length) {
          throw new IOException("wired-image: v3 import shapes mismatch for module " + r.module);
        }
        out.writeInt(r.importShapes.size());
        for (ImportShape sh : r.importShapes) {
          if (sh == null) {
            out.writeByte(0);
            continue;
          }
          out.writeByte(1);
          out.writeUTF(sh.name);
          out.writeInt(sh.kind);
          out.writeInt(sh.wordArgs);
          out.writeInt(sh.refArgs);
          out.writeInt(sh.formalArity);
          out.writeInt(sh.wordSlots);
          out.writeInt(sh.refSlots);
        }
      }
      boolean hasPlan = plan != null && !foreign;
      if (plan != null && foreign) {
        throw new IOException("wired-image: foreign images carry no fast plan");
      }
      out.writeByte(hasPlan ? 1 : 0);
      out.writeByte(foreign ? 1 : 0);
      if (hasPlan) {
        writeFastPlan(out, plan, rows.size());
      }
      out.flush();
    }
    return buf.toByteArray();
  }

  /** Write one length-prefixed string list. */
  private static void writeStrings(DataOutputStream out, List<String> values) throws IOException {
    if (values.size() > 100_000) {
      throw new IOException("wired-image: too many strings");
    }
    out.writeInt(values.size());
    for (String v : values) {
      out.writeUTF(v);
    }
  }

  /** Read one length-prefixed string list (bounded, fail-closed). */
  private static List<String> readStrings(DataInputStream in, String what) throws Linker.Refused {
    int count;
    try {
      count = in.readInt();
    } catch (IOException e) {
      throw new Linker.Refused("wired-image: truncated " + what);
    }
    if (count < 0 || count > 100_000) {
      throw new Linker.Refused("wired-image: bad " + what + " count " + count);
    }
    List<String> out = new ArrayList<>(count);
    try {
      for (int i = 0; i < count; i++) {
        out.add(in.readUTF());
      }
    } catch (IOException e) {
      throw new Linker.Refused("wired-image: truncated " + what + ": " + e.getMessage());
    }
    return out;
  }

  /** Serialize the v2 fast plan (deterministic field order). */
  private static void writeFastPlan(DataOutputStream out, FastPlan plan, int tableSize)
      throws IOException {
    out.writeUTF(plan.rootDeclaringModule);
    out.writeUTF(plan.rootIdKey);
    out.writeByte(plan.isCafRoot ? 1 : 0);
    out.writeInt(plan.entryArity);
    writeStrings(out, plan.entryArgReps);
    writeStrings(out, plan.entryResultReps);
    out.writeInt(plan.entryModule);
    out.writeInt(plan.entryLabel);
    out.writeUTF(plan.entryKey);
    out.writeInt(plan.secondModule);
    out.writeInt(plan.secondLabel);
    if (plan.modules.size() != tableSize) {
      throw new IOException("wired-image: fast plan module count mismatch");
    }
    out.writeInt(plan.sccOrder.length);
    for (int[] scc : plan.sccOrder) {
      if (scc.length > 100_000) {
        throw new IOException("wired-image: SCC too large");
      }
      out.writeInt(scc.length);
      for (int idx : scc) {
        if (idx < 0 || idx >= tableSize) {
          throw new IOException("wired-image: SCC index out of range");
        }
        out.writeInt(idx);
      }
    }
    for (FastModule m : plan.modules) {
      out.writeUTF(m.modulePrefix);
      if (m.constructors.size() > 100_000) {
        throw new IOException("wired-image: too many constructors");
      }
      out.writeInt(m.constructors.size());
      for (FastCon c : m.constructors) {
        out.writeUTF(c.conKey);
        out.writeUTF(c.pretty);
        out.writeInt(c.tag);
        writeStrings(out, c.sem);
        out.writeUTF(c.ipeUnit);
        out.writeUTF(c.ipeModule);
        out.writeUTF(c.ipeName);
      }
      if (m.statics.size() > 100_000) {
        throw new IOException("wired-image: too many statics");
      }
      out.writeInt(m.statics.size());
      for (FastStatic s : m.statics) {
        if (s.flavor < FastStatic.DEFERRED || s.flavor > FastStatic.NULLARY) {
          throw new IOException("wired-image: bad static flavor");
        }
        out.writeByte(s.flavor);
        if (s.flavor != FastStatic.DEFERRED) {
          out.writeUTF(s.key);
          if (s.flavor == FastStatic.ADDR) {
            if (s.addrBytes == null) {
              throw new IOException("wired-image: addr slot without bytes");
            }
            out.writeInt(s.addrBytes.length);
            out.write(s.addrBytes);
          }
        }
      }
      writeFills(out, m.cafFills, tableSize);
      writeFills(out, m.ownCafs, tableSize);
      writeFills(out, m.closureFunctions, tableSize);
      writeFills(out, m.closureCafs, tableSize);
      if (m.staticOwners.size() > 100_000) {
        throw new IOException("wired-image: too many static owners");
      }
      out.writeInt(m.staticOwners.size());
      for (int owner : m.staticOwners) {
        if (owner < 0 || owner >= tableSize) {
          throw new IOException("wired-image: static owner out of range");
        }
        out.writeInt(owner);
      }
    }
    if (plan.staticSlots.size() > 100_000 || plan.buildOrder.size() > 100_000) {
      throw new IOException("wired-image: too many static slots or groups");
    }
    out.writeInt(plan.staticSlots.size());
    for (FastSlotList list : plan.staticSlots) {
      out.writeUTF(list.key);
      if (list.slots.size() > 100_000) {
        throw new IOException("wired-image: too many slots for static");
      }
      out.writeInt(list.slots.size());
      for (FastSlot s : list.slots) {
        if (s.module < 0 || s.module >= tableSize || s.slot < 0) {
          throw new IOException("wired-image: static slot out of range");
        }
        out.writeInt(s.module);
        out.writeInt(s.slot);
      }
    }
    out.writeInt(plan.buildOrder.size());
    for (FastBuildGroup group : plan.buildOrder) {
      if (group.home < -1 || group.home >= tableSize) {
        throw new IOException("wired-image: build group home out of range");
      }
      out.writeInt(group.home);
      writeStrings(out, group.keys);
    }
    if (plan.staticDefs.size() > 100_000) {
      throw new IOException("wired-image: too many static defs");
    }
    out.writeInt(plan.staticDefs.size());
    for (FastStaticDef d : plan.staticDefs) {
      out.writeUTF(d.staticKey);
      out.writeUTF(d.conKey);
      if (d.args.size() > 100_000) {
        throw new IOException("wired-image: too many static args");
      }
      out.writeInt(d.args.size());
      for (FastArg a : d.args) {
        writeFastArg(out, a, tableSize);
      }
    }
    if (plan.extras.size() > 100_000 || plan.directs.size() > 100_000) {
      throw new IOException("wired-image: too many extras or directs");
    }
    out.writeInt(plan.extras.size());
    for (FastExtra e : plan.extras) {
      if (e.module < 0 || e.module >= tableSize) {
        throw new IOException("wired-image: extra module out of range");
      }
      out.writeInt(e.module);
      out.writeUTF(e.key);
      out.writeInt(e.label);
      out.writeUTF(e.kind);
      out.writeUTF(e.name);
    }
    out.writeInt(plan.directs.size());
    for (FastDirect d : plan.directs) {
      out.writeUTF(d.unit);
      out.writeUTF(d.module);
      out.writeUTF(d.name);
      if (d.owner < 0 || d.owner >= tableSize) {
        throw new IOException("wired-image: direct owner out of range");
      }
      out.writeInt(d.owner);
      out.writeInt(d.label);
      out.writeInt(d.arity);
    }
  }

  /** Write one static-constructor argument with range-checked owners. */
  private static void writeFastArg(DataOutputStream out, FastArg a, int tableSize)
      throws IOException {
    if (a.flavor < FastArg.WORD || a.flavor > FastArg.NULL_ADDR) {
      throw new IOException("wired-image: bad static arg flavor");
    }
    out.writeByte(a.flavor);
    switch (a.flavor) {
      case FastArg.WORD -> out.writeLong(a.word);
      case FastArg.NULLARY -> out.writeUTF(a.key);
      case FastArg.ADDR -> {
        out.writeUTF(a.key);
        out.writeInt(a.addrBytes.length);
        out.write(a.addrBytes);
      }
      case FastArg.FUNC, FastArg.CAF -> {
        out.writeUTF(a.key);
        if (a.owner < 0 || a.owner >= tableSize) {
          throw new IOException("wired-image: static arg owner out of range");
        }
        out.writeInt(a.owner);
        out.writeInt(a.label);
        // Wave 33F: v4 images always carry the exact entry shape (the
        // emitter fail-closed refuses a missing or mis-kinded entry, so
        // a null here is an internal defect, never a legacy gap).
        if (a.shape == null) {
          throw new IOException("wired-image: function/caf arg without shape");
        }
        writeShape(out, a.shape);
      }
      case FastArg.STATIC -> {
        out.writeUTF(a.key);
        if (a.owner < 0 || a.owner >= tableSize) {
          throw new IOException("wired-image: static arg owner out of range");
        }
        out.writeInt(a.owner);
      }
      case FastArg.LABEL -> {
        out.writeUTF(a.name);
        out.writeByte(a.what == null ? 0 : 1);
        if (a.what != null) {
          out.writeUTF(a.what);
        }
      }
      case FastArg.NULL_ADDR -> {
      }
      default -> throw new IOException("wired-image: bad static arg flavor");
    }
  }

  /** Write one deferred-fill list with range-checked owner indices. */
  private static void writeFills(DataOutputStream out, List<FastFill> fills, int tableSize)
      throws IOException {
    if (fills.size() > 100_000) {
      throw new IOException("wired-image: too many fills");
    }
    out.writeInt(fills.size());
    for (FastFill f : fills) {
      out.writeInt(f.slot);
      out.writeUTF(f.key);
      out.writeInt(f.label);
      if (f.owner < 0 || f.owner >= tableSize) {
        throw new IOException("wired-image: fill owner out of range");
      }
      out.writeInt(f.owner);
      // Wave 33F: v4 fills always carry the exact entry shape (same
      // fail-closed emitter contract as static-arg shapes above).
      if (f.shape == null) {
        throw new IOException("wired-image: fill without shape");
      }
      writeShape(out, f.shape);
    }
  }

  /**
   * Write one exact entry shape (v4 fill/arg section; always present).
   * Same field order and bounds as the v3 per-import shapes.
   */
  private static void writeShape(DataOutputStream out, ImportShape sh) throws IOException {
    out.writeUTF(sh.name);
    out.writeInt(sh.kind);
    out.writeInt(sh.wordArgs);
    out.writeInt(sh.refArgs);
    out.writeInt(sh.formalArity);
    out.writeInt(sh.wordSlots);
    out.writeInt(sh.refSlots);
  }

  /**
   * Parse and structurally validate an image. Any corruption (bad magic,
   * version, count, truncation, trailing bytes, duplicate module, bad index)
   * is a {@link Linker.Refused}, never a silent legacy fallback.
   */
  static Image parse(byte[] bytes) throws Linker.Refused {
    if (bytes == null) {
      throw new Linker.Refused("wired-image: missing bytes");
    }
    if (bytes.length == 0) {
      throw new Linker.Refused("wired-image: empty image (0 bytes)");
    }
    try (DataInputStream in = new DataInputStream(new ByteArrayInputStream(bytes))) {
      long magic = in.readLong();
      if (magic != MAGIC) {
        throw new Linker.Refused("wired-image: bad magic");
      }
      int version = in.readUnsignedShort();
      if (version < MIN_VERSION || version > VERSION) {
        throw new Linker.Refused("wired-image: unsupported version " + version);
      }
      // v5 stamps the replay epoch; pre-v5 images carry the implicit 0.
      // The epoch is recorded, not enforced here: enforcement is the
      // fast-plan replay gate (Linker.verifyFastRows), so legacy
      // validating links keep reading pre-epoch images exactly as before.
      int replayEpoch = version >= 5 ? in.readInt() : 0;
      int count = in.readInt();
      if (count < 0 || count > 100_000) {
        throw new Linker.Refused("wired-image: bad module count " + count);
      }
      List<String> modules = new ArrayList<>(count);
      Map<String, Row> rows = new LinkedHashMap<>(Math.max(16, count * 2));
      Map<String, String> paths = new LinkedHashMap<>(Math.max(16, count * 2));
      for (int i = 0; i < count; i++) {
        String module = in.readUTF();
        String className = in.readUTF();
        if (module.isEmpty() || className.isEmpty()) {
          throw new Linker.Refused("wired-image: empty module or class name");
        }
        if (rows.containsKey(module)) {
          throw new Linker.Refused("wired-image: duplicate module " + module);
        }
        byte[] classSha = new byte[32];
        in.readFully(classSha);
        byte[] linkJsonSha = new byte[32];
        in.readFully(linkJsonSha);
        int imports = in.readInt();
        if (imports < 0 || imports > 100_000) {
          throw new Linker.Refused("wired-image: bad import count for " + module);
        }
        int[] targets = new int[imports];
        int[] labels = new int[imports];
        for (int j = 0; j < imports; j++) {
          targets[j] = in.readInt();
          labels[j] = in.readInt();
          if (targets[j] < -1 || targets[j] >= count) {
            throw new Linker.Refused("wired-image: import index out of range for " + module);
          }
        }
        int companions = in.readInt();
        if (companions < 0 || companions > 10_000) {
          throw new Linker.Refused("wired-image: bad companion count for " + module);
        }
        List<String> suffixes = new ArrayList<>(companions);
        List<byte[]> shas = new ArrayList<>(companions);
        for (int j = 0; j < companions; j++) {
          String suffix = in.readUTF();
          if (!suffix.startsWith("$")) {
            throw new Linker.Refused("wired-image: bad companion suffix for " + module);
          }
          byte[] sha = new byte[32];
          in.readFully(sha);
          suffixes.add(suffix);
          shas.add(sha);
        }
        String linkJsonPath = "";
        if (version >= 2) {
          linkJsonPath = in.readUTF();
          if (!linkJsonPath.isEmpty()) {
            paths.put(module, linkJsonPath);
          }
        }
        // Wave 33E-P2 v3: exact per-import shapes ride after the path.
        // v1/v2 images carry none: every import stays eager.
        List<ImportShape> shapes = null;
        if (version >= 3) {
          int shapeCount = in.readInt();
          if (shapeCount != imports) {
            throw new Linker.Refused("wired-image: shape count mismatch for " + module);
          }
          shapes = new ArrayList<>(shapeCount);
          for (int j = 0; j < shapeCount; j++) {
            int present = in.readUnsignedByte();
            if (present != 0 && present != 1) {
              throw new Linker.Refused("wired-image: bad shape flag for " + module);
            }
            if (present == 0) {
              if (targets[j] >= 0) {
                throw new Linker.Refused("wired-image: shape-absent wired import " + j
                    + " of " + module);
              }
              shapes.add(null);
              continue;
            }
            if (targets[j] < 0) {
              throw new Linker.Refused("wired-image: shaped null import " + j + " of " + module);
            }
            String name = in.readUTF();
            int kind = in.readInt();
            int wordArgs = in.readInt();
            int refArgs = in.readInt();
            int formalArity = in.readInt();
            int wordSlots = in.readInt();
            int refSlots = in.readInt();
            if (name.isEmpty() || wordArgs < 0 || refArgs < 0 || formalArity < 0
                || wordSlots < 0 || refSlots < 0) {
              throw new Linker.Refused("wired-image: bad shape for " + module);
            }
            shapes.add(new ImportShape(name, kind, wordArgs, refArgs, formalArity,
                wordSlots, refSlots));
          }
        }
        modules.add(module);
        rows.put(module, new Row(module, className, classSha, linkJsonSha,
            targets, labels, shapes, suffixes, shas));
      }
      if (version == 1) {
        if (in.read() != -1) {
          throw new Linker.Refused("wired-image: trailing bytes");
        }
        for (Row r : rows.values()) {
          for (int t : r.importTargets) {
            if (t >= modules.size()) {
              throw new Linker.Refused("wired-image: import index out of range for " + r.module);
            }
          }
        }
        modules.sort(null);
        return new Image(modules, rows);
      }
      int planBit = in.readUnsignedByte();
      if (planBit != 0 && planBit != 1) {
        throw new Linker.Refused("wired-image: bad plan bit");
      }
      int foreignBit = in.readUnsignedByte();
      if (foreignBit != 0 && foreignBit != 1) {
        throw new Linker.Refused("wired-image: bad foreign bit");
      }
      FastPlan fastPlan = null;
      if (planBit == 1) {
        if (foreignBit == 1) {
          throw new Linker.Refused("wired-image: foreign images carry no fast plan");
        }
        fastPlan = readFastPlan(in, count, version);
      }
      if (in.read() != -1) {
        throw new Linker.Refused("wired-image: trailing bytes");
      }
      for (Row r : rows.values()) {
        for (int t : r.importTargets) {
          if (t >= modules.size()) {
            throw new Linker.Refused("wired-image: import index out of range for " + r.module);
          }
        }
      }
      if (fastPlan != null && fastPlan.modules.size() != modules.size()) {
        throw new Linker.Refused("wired-image: fast plan module count mismatch");
      }
      modules.sort(null);
      return new Image(modules, rows, paths, fastPlan, foreignBit == 1, replayEpoch);
    } catch (EOFException e) {
      throw new Linker.Refused(
          "wired-image: truncated: " + (e.getMessage() == null ? "unexpected end of input" : e.getMessage()));
    } catch (IOException e) {
      throw new Linker.Refused(
          "wired-image: unreadable: " + (e.getMessage() == null ? e.toString() : e.getMessage()));
    }
  }

  /** Parse the v2 fast plan (bounds-checked, fail-closed). */
  private static FastPlan readFastPlan(DataInputStream in, int tableSize, int version) throws Linker.Refused {
    try {
      String rootDeclaringModule = in.readUTF();
      String rootIdKey = in.readUTF();
      int cafBit = in.readUnsignedByte();
      if (cafBit != 0 && cafBit != 1) {
        throw new Linker.Refused("wired-image: bad caf bit");
      }
      int entryArity = in.readInt();
      List<String> entryArgReps = readStrings(in, "entry arg_reps");
      List<String> entryResultReps = readStrings(in, "entry result_reps");
      int entryModule = in.readInt();
      int entryLabel = in.readInt();
      String entryKey = in.readUTF();
      int secondModule = in.readInt();
      int secondLabel = in.readInt();
      if (rootDeclaringModule.isEmpty() || rootIdKey.isEmpty() || entryKey.isEmpty()) {
        throw new Linker.Refused("wired-image: empty fast plan root");
      }
      if (entryModule < 0 || entryModule >= tableSize
          || (secondModule != -1 && (secondModule < 0 || secondModule >= tableSize))) {
        throw new Linker.Refused("wired-image: fast plan root module out of range");
      }
      int sccCount = in.readInt();
      if (sccCount < 0 || sccCount > 100_000) {
        throw new Linker.Refused("wired-image: bad SCC count " + sccCount);
      }
      int[][] sccOrder = new int[sccCount][];
      for (int i = 0; i < sccCount; i++) {
        int size = in.readInt();
        if (size < 0 || size > 100_000) {
          throw new Linker.Refused("wired-image: bad SCC size");
        }
        int[] scc = new int[size];
        for (int j = 0; j < size; j++) {
          int idx = in.readInt();
          if (idx < 0 || idx >= tableSize) {
            throw new Linker.Refused("wired-image: SCC index out of range");
          }
          scc[j] = idx;
        }
        sccOrder[i] = scc;
      }
      List<FastModule> fastModules = new ArrayList<>(tableSize);
      for (int m = 0; m < tableSize; m++) {
        fastModules.add(readFastModule(in, tableSize, version));
      }
      int slotKeyCount = in.readInt();
      if (slotKeyCount < 0 || slotKeyCount > 100_000) {
        throw new Linker.Refused("wired-image: bad static slot count " + slotKeyCount);
      }
      List<FastSlotList> slotLists = new ArrayList<>(slotKeyCount);
      for (int i = 0; i < slotKeyCount; i++) {
        String key = in.readUTF();
        int slotCount = in.readInt();
        if (key.isEmpty() || slotCount < 0 || slotCount > 100_000) {
          throw new Linker.Refused("wired-image: bad static slot list");
        }
        List<FastSlot> slots = new ArrayList<>(slotCount);
        for (int j = 0; j < slotCount; j++) {
          int module = in.readInt();
          int slot = in.readInt();
          if (module < 0 || module >= tableSize || slot < 0) {
            throw new Linker.Refused("wired-image: static slot out of range");
          }
          slots.add(new FastSlot(module, slot));
        }
        slotLists.add(new FastSlotList(key, slots));
      }
      int groupCount = in.readInt();
      if (groupCount < 0 || groupCount > 100_000) {
        throw new Linker.Refused("wired-image: bad build group count " + groupCount);
      }
      List<FastBuildGroup> groups = new ArrayList<>(groupCount);
      for (int i = 0; i < groupCount; i++) {
        int home = in.readInt();
        List<String> keys = readStrings(in, "build group");
        if (home < -1 || home >= tableSize || keys.isEmpty()) {
          throw new Linker.Refused("wired-image: bad build group");
        }
        for (String k : keys) {
          if (k.isEmpty()) {
            throw new Linker.Refused("wired-image: bad build group key");
          }
        }
        groups.add(new FastBuildGroup(home, keys));
      }
      int defCount = in.readInt();
      if (defCount < 0 || defCount > 100_000) {
        throw new Linker.Refused("wired-image: bad static def count " + defCount);
      }
      List<FastStaticDef> defs = new ArrayList<>(defCount);
      for (int i = 0; i < defCount; i++) {
        String staticKey = in.readUTF();
        String conKey = in.readUTF();
        int argCount = in.readInt();
        if (staticKey.isEmpty() || conKey.isEmpty() || argCount < 0 || argCount > 100_000) {
          throw new Linker.Refused("wired-image: bad static def");
        }
        List<FastArg> args = new ArrayList<>(argCount);
        for (int j = 0; j < argCount; j++) {
          args.add(readFastArg(in, tableSize, version));
        }
        defs.add(new FastStaticDef(staticKey, conKey, args));
      }
      int extraCount = in.readInt();
      if (extraCount < 0 || extraCount > 100_000) {
        throw new Linker.Refused("wired-image: bad extra count " + extraCount);
      }
      List<FastExtra> extras = new ArrayList<>(extraCount);
      // One extra per (module, name) binding identity: a second record
      // for the same identity (exact duplicate, or a conflicting
      // kind/label/key twin) is malformed, never a tolerated shadow —
      // replay resolves extras by identity, so a twin must not be able
      // to smuggle a mis-kinded or mislabelled record past the parse.
      Set<String> extraIds = new HashSet<>(Math.max(16, extraCount * 2));
      for (int i = 0; i < extraCount; i++) {
        int module = in.readInt();
        String key = in.readUTF();
        int label = in.readInt();
        String kind = in.readUTF();
        String name = in.readUTF();
        if (module < 0 || module >= tableSize || key.isEmpty() || name.isEmpty()
            || label < 0 || (!"caf".equals(kind) && !"function".equals(kind))
            || !extraIds.add(module + "\0" + name)) {
          throw new Linker.Refused("wired-image: bad fast extra");
        }
        extras.add(new FastExtra(module, key, label, kind, name));
      }
      int directCount = in.readInt();
      if (directCount < 0 || directCount > 100_000) {
        throw new Linker.Refused("wired-image: bad direct count " + directCount);
      }
      List<FastDirect> directs = new ArrayList<>(directCount);
      for (int i = 0; i < directCount; i++) {
        String unit = in.readUTF();
        String module = in.readUTF();
        String name = in.readUTF();
        int owner = in.readInt();
        int label = in.readInt();
        int arity = in.readInt();
        if (unit.isEmpty() || module.isEmpty() || name.isEmpty()
            || owner < 0 || owner >= tableSize) {
          throw new Linker.Refused("wired-image: bad fast direct");
        }
        directs.add(new FastDirect(unit, module, name, owner, label, arity));
      }
      return new FastPlan(rootDeclaringModule, rootIdKey, cafBit == 1,
          entryArity, entryArgReps, entryResultReps, entryModule, entryLabel, entryKey,
          secondModule, secondLabel, sccOrder, fastModules, slotLists, groups, defs,
          extras, directs);
    } catch (EOFException e) {
      throw new Linker.Refused("wired-image: truncated fast plan: " + e.getMessage());
    } catch (IOException e) {
      throw new Linker.Refused("wired-image: unreadable fast plan: " + e.getMessage());
    }
  }

  /** Parse one per-module plan record (bounds-checked, fail-closed). */
  private static FastModule readFastModule(DataInputStream in, int tableSize, int version) throws Linker.Refused {
    try {
      String modulePrefix = in.readUTF();
      if (modulePrefix.isEmpty()) {
        throw new Linker.Refused("wired-image: empty module prefix");
      }
      int conCount = in.readInt();
      if (conCount < 0 || conCount > 100_000) {
        throw new Linker.Refused("wired-image: bad constructor count " + conCount);
      }
      List<FastCon> cons = new ArrayList<>(conCount);
      for (int i = 0; i < conCount; i++) {
        String conKey = in.readUTF();
        String pretty = in.readUTF();
        int tag = in.readInt();
        List<String> sem = readStrings(in, "field_reps");
        String ipeUnit = in.readUTF();
        String ipeModule = in.readUTF();
        String ipeName = in.readUTF();
        if (conKey.isEmpty() || pretty.isEmpty()) {
          throw new Linker.Refused("wired-image: bad fast constructor");
        }
        cons.add(new FastCon(conKey, pretty, tag, sem, ipeUnit, ipeModule, ipeName));
      }
      int staticCount = in.readInt();
      if (staticCount < 0 || staticCount > 100_000) {
        throw new Linker.Refused("wired-image: bad static count " + staticCount);
      }
      List<FastStatic> statics = new ArrayList<>(staticCount);
      for (int i = 0; i < staticCount; i++) {
        int flavor = in.readUnsignedByte();
        if (flavor != FastStatic.DEFERRED && flavor != FastStatic.ADDR
            && flavor != FastStatic.NULLARY) {
          throw new Linker.Refused("wired-image: bad static flavor");
        }
        if (flavor == FastStatic.DEFERRED) {
          statics.add(new FastStatic(flavor, "", null));
          continue;
        }
        String key = in.readUTF();
        if (key.isEmpty()) {
          throw new Linker.Refused("wired-image: bad immediate static");
        }
        byte[] addrBytes = null;
        if (flavor == FastStatic.ADDR) {
          int len = in.readInt();
          if (len < 0 || len > 10_000_000) {
            throw new Linker.Refused("wired-image: bad addr length");
          }
          addrBytes = new byte[len];
          in.readFully(addrBytes);
        }
        statics.add(new FastStatic(flavor, key, addrBytes));
      }
      List<FastFill> cafFills = readFills(in, tableSize, version);
      List<FastFill> ownCafs = readFills(in, tableSize, version);
      List<FastFill> closureFunctions = readFills(in, tableSize, version);
      List<FastFill> closureCafs = readFills(in, tableSize, version);
      int ownerCount = in.readInt();
      if (ownerCount < 0 || ownerCount > 100_000) {
        throw new Linker.Refused("wired-image: bad static owner count " + ownerCount);
      }
      List<Integer> staticOwners = new ArrayList<>(ownerCount);
      for (int i = 0; i < ownerCount; i++) {
        int owner = in.readInt();
        if (owner < 0 || owner >= tableSize) {
          throw new Linker.Refused("wired-image: static owner out of range");
        }
        staticOwners.add(owner);
      }
      // Wave 33F: v4 emits no plan static owners (derived static-use
      // homes plus lazy proxies cover the closure); a non-empty list is
      // a corrupt or foreign image, never a legacy gap.
      if (version >= 4 && !staticOwners.isEmpty()) {
        throw new Linker.Refused("wired-image: v4 image carries static owners");
      }
      return new FastModule(modulePrefix, cons, statics, cafFills, ownCafs,
          closureFunctions, closureCafs, staticOwners);
    } catch (EOFException e) {
      throw new Linker.Refused("wired-image: truncated fast module: " + e.getMessage());
    } catch (IOException e) {
      throw new Linker.Refused("wired-image: unreadable fast module: " + e.getMessage());
    }
  }

  /** Parse one deferred-fill list (bounds-checked, fail-closed). */
  private static List<FastFill> readFills(DataInputStream in, int tableSize, int version) throws Linker.Refused {
    int count;
    try {
      count = in.readInt();
    } catch (IOException e) {
      throw new Linker.Refused("wired-image: truncated fills");
    }
    if (count < 0 || count > 100_000) {
      throw new Linker.Refused("wired-image: bad fill count " + count);
    }
    List<FastFill> out = new ArrayList<>(count);
    try {
      for (int i = 0; i < count; i++) {
        int slot = in.readInt();
        String key = in.readUTF();
        int label = in.readInt();
        int owner = in.readInt();
        if (slot < 0 || key.isEmpty() || owner < 0 || owner >= tableSize) {
          throw new Linker.Refused("wired-image: bad fast fill");
        }
        // Wave 33F: v4 fills always carry the exact entry shape; older
        // images carry none (their static/CAF edges stay eager).
        ImportShape shape = version >= 4 ? readShape(in) : null;
        out.add(new FastFill(slot, key, label, owner, shape));
      }
    } catch (IOException e) {
      throw new Linker.Refused("wired-image: truncated fills: " + e.getMessage());
    }
    return out;
  }

  /**
   * Parse one exact entry shape (v4 fill/arg section). Same field order
   * as the writer; kinds are fail-closed to the two fill flavors.
   */
  private static ImportShape readShape(DataInputStream in) throws Linker.Refused {
    try {
      String name = in.readUTF();
      int kind = in.readInt();
      int wordArgs = in.readInt();
      int refArgs = in.readInt();
      int formalArity = in.readInt();
      int wordSlots = in.readInt();
      int refSlots = in.readInt();
      if (name.isEmpty() || wordArgs < 0 || refArgs < 0 || formalArity < 0
          || wordSlots < 0 || refSlots < 0
          || (kind != Abi.FUNCTION && kind != Abi.THUNK)) {
        throw new Linker.Refused("wired-image: bad entry shape");
      }
      return new ImportShape(name, kind, wordArgs, refArgs, formalArity,
          wordSlots, refSlots);
    } catch (IOException e) {
      throw new Linker.Refused("wired-image: truncated entry shape: " + e.getMessage());
    }
  }

  /** Parse one static-constructor argument (bounds-checked, fail-closed). */
  private static FastArg readFastArg(DataInputStream in, int tableSize, int version) throws Linker.Refused {
    try {
      int flavor = in.readUnsignedByte();
      switch (flavor) {
        case FastArg.WORD -> {
          return new FastArg(flavor, in.readLong(), "", -1, -1, "", null, null, null);
        }
        case FastArg.NULLARY -> {
          String key = in.readUTF();
          if (key.isEmpty()) {
            throw new Linker.Refused("wired-image: bad nullary arg");
          }
          return new FastArg(flavor, 0, key, -1, -1, "", null, null, null);
        }
        case FastArg.ADDR -> {
          String key = in.readUTF();
          int len = in.readInt();
          if (key.isEmpty() || len < 0 || len > 10_000_000) {
            throw new Linker.Refused("wired-image: bad addr arg");
          }
          byte[] bytes = new byte[len];
          in.readFully(bytes);
          return new FastArg(flavor, 0, key, -1, -1, "", null, bytes, null);
        }
        case FastArg.FUNC, FastArg.CAF -> {
          String key = in.readUTF();
          int owner = in.readInt();
          int label = in.readInt();
          if (key.isEmpty() || owner < 0 || owner >= tableSize) {
            throw new Linker.Refused("wired-image: bad function/caf arg");
          }
          // Wave 33F: v4 function/caf args always carry the exact entry
          // shape; older images carry none (their owners stay eager).
          ImportShape shape = version >= 4 ? readShape(in) : null;
          return new FastArg(flavor, 0, key, owner, label, "", null, null, shape);
        }
        case FastArg.STATIC -> {
          String key = in.readUTF();
          int owner = in.readInt();
          if (key.isEmpty() || owner < 0 || owner >= tableSize) {
            throw new Linker.Refused("wired-image: bad static arg");
          }
          return new FastArg(flavor, 0, key, owner, -1, "", null, null, null);
        }
        case FastArg.LABEL -> {
          String name = in.readUTF();
          int hasWhat = in.readUnsignedByte();
          if (hasWhat != 0 && hasWhat != 1) {
            throw new Linker.Refused("wired-image: bad label marker");
          }
          String what = hasWhat == 1 ? in.readUTF() : null;
          if (name.isEmpty()) {
            throw new Linker.Refused("wired-image: bad label arg");
          }
          return new FastArg(flavor, 0, "", -1, -1, name, what, null, null);
        }
        case FastArg.NULL_ADDR -> {
          return new FastArg(flavor, 0, "", -1, -1, "", null, null, null);
        }
        default -> throw new Linker.Refused("wired-image: bad static arg flavor " + flavor);
      }
    } catch (EOFException e) {
      throw new Linker.Refused("wired-image: truncated static arg: " + e.getMessage());
    } catch (IOException e) {
      throw new Linker.Refused("wired-image: unreadable static arg: " + e.getMessage());
    }
  }

  /** SHA-256 hex of {@code bytes} (same encoding as the native-asset pins). */
  static String sha256Hex(byte[] bytes) {
    return NativeAssets.sha256Hex(bytes);
  }

  /*
   * Note [Cold-Start SHA-256 Digest Reuse]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The cold link hashes every reached module's class, manifest, and
   * shared-boot bytes (two to four digests per module): one JCA
   * provider lookup plus one digest allocation per hash. The cached
   * per-thread digest removes that repetition for arbitrary byte
   * inputs (no workload-name, symbol, or constant special-casing).
   * `MessageDigest.digest(byte[])` resets the digest, so reuse across
   * sequential hashes is sound; `ThreadLocal` confinement keeps the
   * non-thread-safe digest correct. The unavailable-algorithm verdict
   * is unchanged (still `IllegalStateException` on first use).
   */

  /** Per-thread cached SHA-256 digest (See Note [Cold-Start SHA-256 Digest Reuse]). */
  private static final ThreadLocal<java.security.MessageDigest> SHA256_CACHED =
      ThreadLocal.withInitial(() -> {
        try {
          return java.security.MessageDigest.getInstance("SHA-256");
        } catch (java.security.NoSuchAlgorithmException e) {
          throw new IllegalStateException("SHA-256 unavailable", e);
        }
      });

  /** Raw SHA-256 of {@code bytes} (See Note [Cold-Start SHA-256 Digest Reuse]). */
  static byte[] sha256(byte[] bytes) {
    return SHA256_CACHED.get().digest(bytes);
  }

  /**
   * Shared Leyden JAR entry carrying sorted SHA-256 digests. Wave 35D v4
   * keys are exact ZIP entry paths for BOTH {@code hs/**.class} and
   * {@code hs/**.link.json} (e.g. {@code hs/ghc-internal/GHC/Internal/Base.class}
   * and {@code hs/ghc-internal/GHC/Internal/Base.link.json}), so the cold
   * fork verifies a wired row's class, manifest, and companion bytes with
   * zero inflation from the program jar.
   */
  static final String BOOT_DIGESTS_ENTRY = "META-INF/ghcjvm/boot-digests.bin";

  /** Magic + v1 header for {@link #BOOT_DIGESTS_ENTRY}: {@code "GJBD\0\0\0\1"}. */
  private static final long BOOT_DIGESTS_MAGIC = 0x474A4244_00000001L;

  private static volatile Map<String, byte[]> cachedSharedBootDigests;

  /**
   * Wave 35D test seam: when non-null, {@link #sharedBootDigests()}
   * returns this table instead of reading the code-source JAR. Tests set
   * and clear it around one link; production never sets it.
   */
  static volatile Map<String, byte[]> sharedBootDigestsForTests = null;

  /**
   * Read {@link #BOOT_DIGESTS_ENTRY} from {@code anchor}'s own code-source JAR
   * (never through arbitrary parent-classpath shadowing). Returns an empty map
   * when {@code anchor} lives in a directory or its JAR has no boot-digests
   * table; throws {@link IOException} on a corrupt table.
   */
  static Map<String, byte[]> readBootDigestsFromSameCodeSource(Class<?> anchor) throws IOException {
    java.security.CodeSource cs = anchor.getProtectionDomain().getCodeSource();
    if (cs == null || cs.getLocation() == null) {
      return Map.of();
    }
    Path root;
    try {
      root = Path.of(cs.getLocation().toURI());
    } catch (java.net.URISyntaxException | RuntimeException e) {
      return Map.of();
    }
    if (!Files.isRegularFile(root)) {
      return Map.of();
    }
    byte[] raw;
    try (java.util.jar.JarFile jf = new java.util.jar.JarFile(root.toFile())) {
      java.util.jar.JarEntry entry = jf.getJarEntry(BOOT_DIGESTS_ENTRY);
      if (entry == null) {
        return Map.of();
      }
      try (java.io.InputStream in = jf.getInputStream(entry)) {
        raw = in.readAllBytes();
      }
    }
    try (DataInputStream in = new DataInputStream(new ByteArrayInputStream(raw))) {
      long magic = in.readLong();
      if (magic != BOOT_DIGESTS_MAGIC) {
        throw new IOException("boot-digests: bad magic");
      }
      int count = in.readInt();
      if (count < 0 || count > 100_000) {
        throw new IOException("boot-digests: bad count " + count);
      }
      Map<String, byte[]> out = new java.util.HashMap<>(count * 2);
      for (int i = 0; i < count; i++) {
        int nameLen = in.readUnsignedShort();
        byte[] nameBytes = new byte[nameLen];
        in.readFully(nameBytes);
        String internal = new String(nameBytes, java.nio.charset.StandardCharsets.UTF_8);
        byte[] sha = new byte[32];
        in.readFully(sha);
        if (out.put(internal, sha) != null) {
          throw new IOException("boot-digests: duplicate entry " + internal);
        }
      }
      if (in.read() != -1) {
        throw new IOException("boot-digests: trailing bytes");
      }
      return java.util.Collections.unmodifiableMap(out);
    }
  }

  /**
   * Wave 33H zero-allocation boot-digest table: the exact {@link
   * #BOOT_DIGESTS_ENTRY} bytes plus per-entry offsets, parsed once and
   * queried by UTF-8 byte binary search directly in {@code raw}. The
   * script sorts entries, so the parse enforces strictly increasing
   * order (duplicates or unsorted rows refuse); a lookup allocates one
   * query byte array and never a per-entry {@code String}, {@code
   * byte[32]}, or map node.
   */
  static final class BootDigestTable {
    private final byte[] raw;
    private final int[] offsets;
    private final int count;

    private BootDigestTable(byte[] raw, int[] offsets) {
      this.raw = raw;
      this.offsets = offsets;
      this.count = offsets.length;
    }

    /** Number of digest rows. */
    int size() {
      return count;
    }

    /** True when the table holds no rows. */
    boolean isEmpty() {
      return count == 0;
    }

    /**
     * Parse one {@code boot-digests.bin} image, fail-closed: bad magic,
     * count, name length, truncation, duplicate/unsorted rows, or
     * trailing bytes all throw. The input array is retained, never
     * copied; callers must not mutate it afterwards.
     */
    static BootDigestTable parse(byte[] raw) throws IOException {
      if (raw == null || raw.length < 12) {
        throw new IOException("boot-digests: truncated header");
      }
      int pos = 0;
      long magic = ((long) (raw[pos] & 0xFF) << 56) | ((long) (raw[pos + 1] & 0xFF) << 48)
          | ((long) (raw[pos + 2] & 0xFF) << 40) | ((long) (raw[pos + 3] & 0xFF) << 32)
          | ((long) (raw[pos + 4] & 0xFF) << 24) | ((long) (raw[pos + 5] & 0xFF) << 16)
          | ((long) (raw[pos + 6] & 0xFF) << 8) | (raw[pos + 7] & 0xFF);
      pos += 8;
      if (magic != BOOT_DIGESTS_MAGIC) {
        throw new IOException("boot-digests: bad magic");
      }
      int count = ((raw[pos] & 0xFF) << 24) | ((raw[pos + 1] & 0xFF) << 16)
          | ((raw[pos + 2] & 0xFF) << 8) | (raw[pos + 3] & 0xFF);
      pos += 4;
      if (count < 0 || count > 100_000) {
        throw new IOException("boot-digests: bad count " + count);
      }
      int[] offsets = new int[count];
      int prevOff = -1;
      for (int i = 0; i < count; i++) {
        if (pos + 2 > raw.length) {
          throw new IOException("boot-digests: truncated entry " + i);
        }
        int nameLen = ((raw[pos] & 0xFF) << 8) | (raw[pos + 1] & 0xFF);
        if (pos + 2 + nameLen + 32 > raw.length) {
          throw new IOException("boot-digests: truncated entry " + i);
        }
        offsets[i] = pos;
        if (prevOff >= 0 && compareEntries(raw, prevOff, raw, pos) >= 0) {
          throw new IOException("boot-digests: duplicate or unsorted entry " + i);
        }
        prevOff = pos;
        pos += 2 + nameLen + 32;
      }
      if (pos != raw.length) {
        throw new IOException("boot-digests: trailing bytes");
      }
      return new BootDigestTable(raw, offsets);
    }

    /** Unsigned lexicographic compare of two entries' name bytes. */
    private static int compareEntries(byte[] a, int aOff, byte[] b, int bOff) {
      int aLen = ((a[aOff] & 0xFF) << 8) | (a[aOff + 1] & 0xFF);
      int bLen = ((b[bOff] & 0xFF) << 8) | (b[bOff + 1] & 0xFF);
      int n = Math.min(aLen, bLen);
      for (int i = 0; i < n; i++) {
        int x = a[aOff + 2 + i] & 0xFF;
        int y = b[bOff + 2 + i] & 0xFF;
        if (x != y) {
          return x - y;
        }
      }
      return aLen - bLen;
    }

    /**
     * True when {@code entryPath} is present and its recorded digest
     * equals {@code expectedSha256}. A missing entry, a null entry, or
     * a digest of the wrong length answers false (never throws): the
     * caller falls back to fetch-and-verify.
     */
    boolean matchesDigest(String entryPath, byte[] expectedSha256) {
      if (entryPath == null || expectedSha256 == null || expectedSha256.length != 32) {
        return false;
      }
      byte[] query = entryPath.getBytes(java.nio.charset.StandardCharsets.UTF_8);
      int lo = 0;
      int hi = count - 1;
      while (lo <= hi) {
        int mid = (lo + hi) >>> 1;
        int off = offsets[mid];
        int cmp = compareQuery(query, raw, off);
        if (cmp == 0) {
          int nameLen = ((raw[off] & 0xFF) << 8) | (raw[off + 1] & 0xFF);
          int shaOff = off + 2 + nameLen;
          for (int i = 0; i < 32; i++) {
            if (raw[shaOff + i] != expectedSha256[i]) {
              return false;
            }
          }
          return true;
        }
        if (cmp < 0) {
          hi = mid - 1;
        } else {
          lo = mid + 1;
        }
      }
      return false;
    }

    /** Unsigned lexicographic compare of a query against one entry's name bytes. */
    private static int compareQuery(byte[] query, byte[] raw, int off) {
      int nameLen = ((raw[off] & 0xFF) << 8) | (raw[off + 1] & 0xFF);
      int n = Math.min(query.length, nameLen);
      for (int i = 0; i < n; i++) {
        int x = query[i] & 0xFF;
        int y = raw[off + 2 + i] & 0xFF;
        if (x != y) {
          return x - y;
        }
      }
      return query.length - nameLen;
    }
  }

  private static volatile BootDigestTable cachedBootDigestTable;

  /**
   * Read the raw {@link #BOOT_DIGESTS_ENTRY} bytes visible to {@link
   * JarMain}'s loader (the shared-JAR entry on Leyden {@code -cp}
   * launches), falling back to {@link JarMain}'s own code-source JAR.
   * Returns null when no table is visible. The caller parses once and
   * caches; this method itself allocates only for the read.
   */
  static byte[] readBootDigestsRaw() {
    try (java.io.InputStream in =
        JarMain.class.getResourceAsStream("/" + BOOT_DIGESTS_ENTRY)) {
      if (in != null) {
        byte[] raw = in.readAllBytes();
        if (raw.length > 0) {
          return raw;
        }
      }
    } catch (IOException | RuntimeException e) {
      // Fall through to the code-source JAR probe below.
    }
    java.security.CodeSource cs = JarMain.class.getProtectionDomain().getCodeSource();
    if (cs == null || cs.getLocation() == null) {
      return null;
    }
    Path root;
    try {
      root = Path.of(cs.getLocation().toURI());
    } catch (java.net.URISyntaxException | RuntimeException e) {
      return null;
    }
    if (!Files.isRegularFile(root)) {
      return null;
    }
    try (java.util.jar.JarFile jf = new java.util.jar.JarFile(root.toFile())) {
      java.util.jar.JarEntry entry = jf.getJarEntry(BOOT_DIGESTS_ENTRY);
      if (entry == null) {
        return null;
      }
      try (java.io.InputStream in = jf.getInputStream(entry)) {
        return in.readAllBytes();
      }
    } catch (IOException | RuntimeException e) {
      return null;
    }
  }

  /**
   * Cached zero-allocation shared-boot digest table for Leyden {@code
   * -cp <shared.jar>:<program.jar>} launches ({@code -Dghcjvm.app.jar}
   * set). Null when the test seam owns digests (the caller uses the
   * {@code Map} seam instead), when no app jar is set, or when no table
   * is visible or parses. A corrupt table is never cached: every call
   * retries until a valid table appears.
   */
  private static boolean hasAppJar() {
    String appJar = System.getProperty("ghcjvm.app.jar");
    return appJar != null && !appJar.isEmpty();
  }

  static BootDigestTable sharedBootDigestTable() {
    if (sharedBootDigestsForTests != null || !hasAppJar()) {
      return null;
    }
    BootDigestTable hit = cachedBootDigestTable;
    if (hit != null) {
      return hit;
    }
    byte[] raw = readBootDigestsRaw();
    if (raw == null || raw.length == 0) {
      return null;
    }
    BootDigestTable parsed;
    try {
      parsed = BootDigestTable.parse(raw);
    } catch (IOException | RuntimeException e) {
      return null;
    }
    cachedBootDigestTable = parsed;
    return parsed;
  }

  /**
   * Cached shared-boot digest table for Leyden {@code -cp <shared.jar>:<program.jar>}
   * launches ({@code -Dghcjvm.app.jar} set). Empty on standalone {@code -jar}
   * or development-directory runs.
   */
  static Map<String, byte[]> sharedBootDigests() {
    Map<String, byte[]> testSeam = sharedBootDigestsForTests;
    if (testSeam != null) {
      return testSeam;
    }
    if (!hasAppJar()) {
      return Map.of();
    }
    Map<String, byte[]> hit = cachedSharedBootDigests;
    if (hit != null) {
      return hit;
    }
    Map<String, byte[]> parsed;
    try {
      parsed = readBootDigestsFromSameCodeSource(JarMain.class);
    } catch (IOException | RuntimeException e) {
      parsed = Map.of();
    }
    cachedSharedBootDigests = parsed;
    return parsed;
  }

  /** True when {@code candidate} and {@code anchor} share the exact non-null code-source URL. */
  static boolean sameCodeSource(Class<?> candidate, Class<?> anchor) {
    if (candidate == null || anchor == null) {
      return false;
    }
    java.security.CodeSource a = candidate.getProtectionDomain().getCodeSource();
    java.security.CodeSource b = anchor.getProtectionDomain().getCodeSource();
    if (a == null || b == null || a.getLocation() == null || b.getLocation() == null) {
      return false;
    }
    return a.getLocation().equals(b.getLocation());
  }
}
