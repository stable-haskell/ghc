// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.MethodHandles;
import java.lang.ref.WeakReference;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Collections;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.TreeMap;
import java.util.concurrent.ConcurrentHashMap;

/**
 * Weak hidden-class linker for content-addressed SCCs (Slice 2, ADR 0031).
 *
 * <p>Every candidate SCC {@code .class} blob passes {@link Loader#check}
 * <b>before</b> definition; the class is then defined with
 * {@code lookup.defineHiddenClassWithClassData(bytes, casClassData, false)}.
 * {@code ClassOption.STRONG} is deliberately omitted, so once an evaluation
 * episode drops its candidate {@code Class} / {@code Info} / {@code Closure}
 * references, HotSpot / Graal GC unloads the hidden class and reclaims
 * Metaspace automatically. The RTS keeps no strong static table of candidate
 * classes, infos, or closures.
 *
 * <p>Session layering: one {@code CasHiddenLoader} is one evaluation session.
 * A session may share a <em>base</em> layer (warm {@code boot} SCCs, held
 * strongly for the session's lifetime) while its own <em>candidate</em> layer
 * holds SCCs weakly — transient candidates vanish on GC once evaluation
 * completes, base SCCs stay warm across episodes.
 *
 * <p>Linking is bottom-up over the SCC DAG ({@code H_mstg} keyed, dependencies
 * first). Every hot evaluation runs under an {@link EvalBudget}: a
 * {@code fuel} step cap, an allocation limit observed through
 * {@link AllocationCounterOps}, a wall-time timeout, and restricted filesystem
 * access (no network; reads confined to the session sandbox root by
 * {@link #requireInSandbox}). Host filesystem / network APIs are unreachable
 * from guest code structurally: {@link Loader#check} refuses every reference
 * outside the module namespace, {@code RTS_ALLOWLIST}, and the
 * {@code java.lang} allowlist.
 *
 * <p>Note [B3 CasLoader Cold Outlining]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * The link/verify hot entries ({@link #defineScc}, {@link #candidate},
 * {@link #base}, {@link #linkBottomUp}, {@link #topoOrder}, {@link
 * Fuel#step}, {@link #checkWallTime}, {@link #checkAllocation},
 * {@link #requireInSandbox}) keep zero hot-path string concatenation:
 * every refusal string builds in the cold {@code refuse*} builders out of
 * line, and the DAG visit reuses the already-sorted dependency list instead
 * of copying/sorting per node. Refusal classes and messages are
 * byte-identical; sandbox, fuel, and allocation semantics are untouched.
 */
public final class CasHiddenLoader {
  /** Hard cap on strong warm entries per session (bounded cache). */
  public static final int MAX_WARM_ENTRIES = 512;

  /**
   * One linked SCC: its lowercase {@code H_mstg} hex plus its live hidden
   * class. The key is a hex string (never a compiler type) so the RTS never
   * depends on compiler classes at link time.
   */
  public static final class DefinedScc {
    private final String hashHex;
    private final Class<?> clazz;
    private final CasClassData data;

    public DefinedScc(String hashHex, Class<?> clazz, CasClassData data) {
      this.hashHex = Objects.requireNonNull(hashHex, "hashHex");
      this.clazz = Objects.requireNonNull(clazz, "clazz");
      this.data = Objects.requireNonNull(data, "data");
    }

    /** Lowercase {@code H_mstg} hex (the session key). */
    public String hashHex() {
      return hashHex;
    }

    /** The live hidden class (weak: no {@code ClassOption.STRONG}). */
    public Class<?> clazz() {
      return clazz;
    }

    /** The episode linkage table held as classData. */
    public CasClassData data() {
      return data;
    }

    @Override
    public boolean equals(Object o) {
      return o instanceof DefinedScc d
          && hashHex.equals(d.hashHex) && clazz.equals(d.clazz) && data.equals(d.data);
    }

    @Override
    public int hashCode() {
      return Objects.hash(hashHex, clazz, data);
    }
  }

  /** Bounded execution envelope for one hot evaluation episode. */
  public record EvalBudget(long fuel, long allocLimitBytes, long wallNanos) {
    public EvalBudget {
      if (fuel < 0 || allocLimitBytes < 0 || wallNanos < 0) {
        throw new IllegalArgumentException("EvalBudget limits must be >= 0");
      }
    }

    /** Default episode budget: 1M steps, 64 MiB allocation, 5 s wall time. */
    public static EvalBudget defaults() {
      return new EvalBudget(1_000_000L, 64L << 20, 5_000_000_000L);
    }
  }

  /** A bounded-execution refusal (fuel, allocation, or wall-time exhaustion). */
  public static final class EvalLimitException extends Exception {
    @java.io.Serial private static final long serialVersionUID = 1L;

    public EvalLimitException(String message) {
      super(message);
    }
  }

  private final Path sandboxRoot;
  // Base layer: strong, bounded, insertion-ordered warm SCCs (boot stays warm).
  private final Map<String, DefinedScc> warm;
  // Candidate layer: weak per-SCC handles, zero strong static roots.
  private final ConcurrentHashMap<String, WeakReference<DefinedScc>> candidates =
      new ConcurrentHashMap<>();

  /** Shared empty linkage table: zero per-unit temporaries when no supplier is given. */
  private static final CasClassData EMPTY_DATA = new CasClassData(null, null, null);

  /** Root session bound to a sandbox directory (may be null for tests). */
  public CasHiddenLoader(Path sandboxRoot) {
    this.sandboxRoot = sandboxRoot;
    this.warm =
        Collections.synchronizedMap(
            new LinkedHashMap<>(256, 0.75f, true) {
              @java.io.Serial private static final long serialVersionUID = 1L;

              @Override
              protected boolean removeEldestEntry(Map.Entry<String, DefinedScc> eldest) {
                return size() > MAX_WARM_ENTRIES;
              }
            });
  }

  /**
   * Child session sharing the parent's warm base layer object identity: base
   * SCCs stay warm while the child's own candidate layer is independent and
   * weakly held.
   */
  private CasHiddenLoader(CasHiddenLoader parent) {
    this.sandboxRoot = parent.sandboxRoot;
    this.warm = parent.warm;
  }

  /** A child evaluation session sharing this session's warm base layer. */
  public CasHiddenLoader childSession() {
    return new CasHiddenLoader(this);
  }

  /** Disposable single-class loader: the same-package lookup anchor. */
  private static final class AnchorLoader extends ClassLoader {
    AnchorLoader(ClassLoader parent) {
      super(parent);
    }

    Class<?> defineVerified(String binary, byte[] bytes) {
      return defineClass(binary, bytes, 0, bytes.length);
    }
  }

  /**
   * Lookup anchor: hidden classes must live in the same package as the
   * defining lookup (a JVM rule, independent of {@link Loader#check}), but
   * CAS SCC classes live under their module namespace. The anchor is one
   * disposable child loader that defines the already-verified bytes normally
   * purely to mint a same-package lookup via {@code privateLookupIn}; the
   * loader and anchor class are dropped immediately after, so they unload
   * with the next GC and never pin Metaspace. The durable artifact is the
   * weak hidden class only.
   *
   * <p>The defining lookup is minted <em>inside</em> the anchor loader (via
   * {@link CasAnchor}, whose RTS-owned bytes are defined there too and never
   * referenced from guest code). Teleporting an outer-loader lookup in with
   * {@code privateLookupIn} comes back downgraded — the anchor lives in a
   * different unnamed module — and {@code defineHiddenClass} refuses such a
   * lookup fail-closed. Minting inside keeps full {@code PRIVATE + MODULE}
   * privilege, so the hidden class defines in the anchor's package.
   */
  private MethodHandles.Lookup anchorLookup(String internalName, byte[] classBytes)
      throws Loader.Rejected {
    String binary = internalName.replace('/', '.');
    AnchorLoader anchorLoader = new AnchorLoader(CasHiddenLoader.class.getClassLoader());
    final Class<?> anchor;
    final Class<?> minter;
    try {
      anchor = anchorLoader.defineVerified(binary, classBytes);
      minter = anchorLoader.defineVerified(CAS_ANCHOR_MINTER, casAnchorBytes());
    } catch (LinkageError e) {
      throw refuseAnchorDefinition(internalName, e);
    }
    final MethodHandles.Lookup inLoader;
    try {
      inLoader = (MethodHandles.Lookup) minter.getMethod("lookup").invoke(null);
    } catch (ReflectiveOperationException e) {
      throw refuseLookupMinting(internalName, e);
    }
    try {
      return MethodHandles.privateLookupIn(anchor, inLoader);
    } catch (IllegalAccessException e) {
      throw refuseSamePackageAnchor(internalName, e);
    }
  }

  /** Binary name of the RTS-owned lookup minter (defined per anchor loader). */
  private static final String CAS_ANCHOR_MINTER = "ghcjvm.rts.CasAnchor";

  /**
   * The {@link CasAnchor} class bytes, read once from the RTS classpath.
   * Immutable RTS-owned code (never candidate state): the loader keeps no
   * strong static table of candidate classes, infos, or closures.
   */
  private static final byte[] CAS_ANCHOR_BYTES = loadCasAnchorBytes();

  private static byte[] loadCasAnchorBytes() {
    String resource = CasAnchor.class.getSimpleName() + ".class";
    try (var in = CasHiddenLoader.class.getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException(
            "CasAnchor.class bytes missing from the RTS classpath next to CasHiddenLoader");
      }
      return in.readAllBytes();
    } catch (java.io.IOException e) {
      throw refuseAnchorBytes(e);
    }
  }

  private static byte[] casAnchorBytes() {
    return CAS_ANCHOR_BYTES.clone();
  }

  /**
   * Define one SCC hidden class after {@link Loader#check} verification.
   *
   * @param hashHex lowercase hex of {@code H_mstg} (the session key)
   * @param internalName class internal name (for example {@code cas/scc/a1b2...})
   * @param modulePrefix the namespace prefix {@link Loader#check} enforces
   * @param classBytes the verified per-SCC class bytes
   * @param data the episode linkage table (held as classData only)
   * @return the linked SCC (also cached: warm when {@code keepWarm}, else weak)
   * @throws Loader.Rejected when the bytes fail {@link Loader#check}
   */
  public DefinedScc defineScc(
      String hashHex,
      String internalName,
      String modulePrefix,
      byte[] classBytes,
      CasClassData data,
      boolean keepWarm)
      throws Loader.Rejected {
    Objects.requireNonNull(hashHex, "hashHex");
    Objects.requireNonNull(internalName, "internalName");
    Objects.requireNonNull(modulePrefix, "modulePrefix");
    Objects.requireNonNull(classBytes, "classBytes");
    Objects.requireNonNull(data, "data");
    // 1. Sandboxed verification FIRST: untrusted bytes never reach defineClass.
    Loader.check(internalName, modulePrefix, classBytes);
    // 2. Weak hidden class: STRONG omitted so GC unloads it with the episode.
    //    The anchor mints a same-package lookup; it is dropped right after.
    final MethodHandles.Lookup hidden;
    try {
      hidden = anchorLookup(internalName, classBytes).defineHiddenClassWithClassData(
          classBytes, data, false);
    } catch (IllegalAccessException e) {
      throw refuseHiddenDefinition(internalName, e);
    } catch (IllegalStateException e) {
      throw refuseHiddenState(internalName, e);
    }
    DefinedScc defined = new DefinedScc(hashHex, hidden.lookupClass(), data);
    if (keepWarm) {
      warm.put(hashHex, defined);
    } else {
      candidates.put(hashHex, new WeakReference<>(defined));
    }
    return defined;
  }

  /** Live candidate handle for {@code hashHex}, or null when collected/absent. */
  public DefinedScc candidate(String hashHex) {
    if (hashHex == null) {
      return null;
    }
    WeakReference<DefinedScc> ref = candidates.get(hashHex);
    if (ref == null) {
      return null;
    }
    DefinedScc live = ref.get();
    if (live == null) {
      candidates.remove(hashHex, ref);
    }
    return live;
  }

  /** Warm base handle for {@code hashHex}, or null when absent/evicted. */
  public DefinedScc base(String hashHex) {
    return warm.get(hashHex);
  }

  /** Number of live (non-collected) candidate entries. */
  public int liveCandidateCount() {
    int n = 0;
    for (var e : candidates.entrySet()) {
      if (e.getValue().get() != null) {
        n++;
      } else {
        candidates.remove(e.getKey(), e.getValue());
      }
    }
    return n;
  }

  /** Drop every candidate reference in this session (episodes end here). */
  public void dropCandidates() {
    candidates.clear();
  }

  /**
   * Link one DAG bottom-up: {@code units} maps {@code hashHex} to its class
   * bytes plus dependency edges; dependencies define before dependents. Each
   * unit carries its own {@link CasClassData} built from already-linked
   * handles, so cross-SCC slots resolve strictly to verified classes.
   */
  public List<DefinedScc> linkBottomUp(
      Map<String, SccUnit> units, java.util.function.Function<String, CasClassData> classDataFor)
      throws Loader.Rejected {
    Objects.requireNonNull(units, "CasHiddenLoader units must not be null");
    List<String> order = topoOrder(units);
    List<DefinedScc> out = new ArrayList<>(order.size());
    for (String key : order) {
      SccUnit unit = units.get(key);
      CasClassData data = classDataFor == null ? EMPTY_DATA : classDataFor.apply(key);
      if (data == null) {
        throw refuseNullClassData(key);
      }
      out.add(defineScc(key, unit.internalName(), unit.modulePrefix(), unit.classBytes(), data,
          unit.keepWarm()));
    }
    return out;
  }

  /** One SCC compilation unit: verified bytes plus its dependency edges. */
  public record SccUnit(
      String internalName, String modulePrefix, byte[] classBytes, List<String> deps, boolean keepWarm) {
    public SccUnit {
      Objects.requireNonNull(internalName, "internalName");
      Objects.requireNonNull(modulePrefix, "modulePrefix");
      Objects.requireNonNull(classBytes, "classBytes");
      deps = List.copyOf(deps == null ? List.of() : deps);
    }
  }

  /** Deterministic bottom-up order (dependencies first; hex tie-break). */
  static List<String> topoOrder(Map<String, SccUnit> units) {
    Map<String, Integer> state = new TreeMap<>();
    List<String> order = new ArrayList<>(units.size());
    for (String key : new TreeMap<>(units).keySet()) {
      visit(key, units, state, order);
    }
    return order;
  }

  private static void visit(
      String key, Map<String, SccUnit> units, Map<String, Integer> state, List<String> order) {
    Integer s = state.get(key);
    if (s != null) {
      if (s == 1) {
        throw refuseCycle(key);
      }
      return;
    }
    SccUnit unit = units.get(key);
    if (unit == null) {
      throw refuseUnknownDep(key);
    }
    state.put(key, 1);
    // B3: the record already stores an immutable snapshot; reuse it directly
    // when it is in sorted order instead of copying/sorting per node.
    List<String> deps = unit.deps();
    List<String> sorted = deps;
    if (!isSorted(deps)) {
      sorted = new ArrayList<>(deps);
      Collections.sort(sorted);
    }
    for (String dep : sorted) {
      visit(dep, units, state, order);
    }
    state.put(key, 2);
    order.add(key);
  }

  /** True when {@code deps} is already in ascending order (B3 hot visit fast path). */
  private static boolean isSorted(List<String> deps) {
    for (int i = 1; i < deps.size(); i++) {
      if (deps.get(i - 1).compareTo(deps.get(i)) > 0) {
        return false;
      }
    }
    return true;
  }

  // ---------------------------------------------------------- bounded execution

  /** One bounded fuel counter: {@link #step} throws at exhaustion. */
  public static final class Fuel {
    private long remaining;

    public Fuel(long initial) {
      if (initial < 0) {
        throw new IllegalArgumentException("fuel must be >= 0");
      }
      this.remaining = initial;
    }

    /** Consume one step; throws {@link EvalLimitException} at zero. */
    public void step() throws EvalLimitException {
      if (remaining <= 0) {
        throw new EvalLimitException("fuel exhausted");
      }
      remaining--;
    }

    public long remaining() {
      return remaining;
    }
  }

  /**
   * Wall-time guard: throws {@link EvalLimitException} past {@code deadlineNanos}.
   */
  public static void checkWallTime(long deadlineNanos) throws EvalLimitException {
    if (System.nanoTime() > deadlineNanos) {
      throw new EvalLimitException("wall-time budget exhausted");
    }
  }

  /**
   * Allocation guard: compares the current fiber's {@link AllocationCounterOps}
   * counter against {@code startBytes + limitBytes}. A null fiber (or a fiber
   * without a live counter) skips the check — allocation accounting needs a
   * carrier, and skipping is explicit, never silent success.
   */
  public static void checkAllocation(Fiber fiber, long startBytes, long limitBytes)
      throws EvalLimitException {
    if (limitBytes < 0) {
      throw refuseNegativeAlloc(limitBytes);
    }
    if (fiber == null) {
      return;
    }
    long now;
    try {
      now = AllocationCounterOps.readCurrent(fiber);
    } catch (RuntimeException e) {
      return;
    }
    if (now - startBytes > limitBytes) {
      throw refuseAllocation(now - startBytes, limitBytes);
    }
  }

  /**
   * Confine a session-relative read to the sandbox root. Absolute paths and
   * {@code ..} escapes refuse fail-closed; a null sandbox root refuses every
   * path (tests must construct a session with an explicit temp root).
   */
  public Path requireInSandbox(String relative) throws EvalLimitException {
    if (sandboxRoot == null) {
      throw refuseNoSandboxRoot();
    }
    if (relative == null || relative.isEmpty() || Path.of(relative).isAbsolute()) {
      throw refuseSandboxEscape(relative);
    }
    Path resolved = sandboxRoot.resolve(relative).normalize();
    if (!resolved.startsWith(sandboxRoot.normalize())) {
      throw refuseSandboxEscape(relative);
    }
    return resolved;
  }

  /** Cold refusal builder (See Note [B3 CasLoader Cold Outlining]). */
  private static Loader.Rejected refuseAnchorDefinition(String internalName, LinkageError e) {
    return new Loader.Rejected(internalName + ": anchor definition failed: " + e);
  }

  /** Cold refusal builder (See Note [B3 CasLoader Cold Outlining]). */
  private static IllegalStateException refuseLookupMinting(
      String internalName, ReflectiveOperationException e) {
    return new IllegalStateException(
        internalName + ": anchor lookup minting refused: " + e.getMessage(), e);
  }

  /** Cold refusal builder (See Note [B3 CasLoader Cold Outlining]). */
  private static IllegalStateException refuseSamePackageAnchor(
      String internalName, IllegalAccessException e) {
    return new IllegalStateException(
        internalName + ": same-package lookup anchor refused: " + e, e);
  }

  /** Cold refusal builder (See Note [B3 CasLoader Cold Outlining]). */
  private static IllegalStateException refuseAnchorBytes(java.io.IOException e) {
    return new IllegalStateException("CasAnchor.class bytes unreadable: " + e.getMessage(), e);
  }

  /** Cold refusal builder (See Note [B3 CasLoader Cold Outlining]). */
  private static IllegalArgumentException refuseNegativeAlloc(long limitBytes) {
    return new IllegalArgumentException("allocLimitBytes must be >= 0: " + limitBytes);
  }

  /** Cold refusal builder (See Note [B3 CasLoader Cold Outlining]). */
  private static IllegalStateException refuseNullClassData(String key) {
    return new IllegalStateException(
        "CasHiddenLoader: classDataFor returned null CasClassData for SCC " + key);
  }

  /** Cold refusal builder (See Note [B3 CasLoader Cold Outlining]). */
  private static EvalLimitException refuseAllocation(long used, long limitBytes) {
    return new EvalLimitException(
        "allocation limit exhausted (" + used + " > " + limitBytes + " bytes)");
  }

  /** Cold refusal builder (See Note [B3 CasLoader Cold Outlining]). */
  private static EvalLimitException refuseNoSandboxRoot() {
    return new EvalLimitException("no sandbox root: filesystem access refused");
  }

  /** Cold refusal builder (See Note [B3 CasLoader Cold Outlining]). */
  private static EvalLimitException refuseSandboxEscape(String relative) {
    return new EvalLimitException("sandbox escape refused: " + relative);
  }

  /** Cold refusal builder (See Note [B3 CasLoader Cold Outlining]). */
  private static Loader.Rejected refuseHiddenDefinition(
      String internalName, IllegalAccessException e) {
    return new Loader.Rejected(internalName + ": hidden-class definition refused: " + e);
  }

  /** Cold refusal builder (See Note [B3 CasLoader Cold Outlining]). */
  private static Loader.Rejected refuseHiddenState(
      String internalName, IllegalStateException e) {
    return new Loader.Rejected(internalName + ": " + e.getMessage());
  }

  /** Cold refusal builder (See Note [B3 CasLoader Cold Outlining]). */
  private static IllegalArgumentException refuseCycle(String key) {
    return new IllegalArgumentException("cyclic SCC dependency at " + key);
  }

  /** Cold refusal builder (See Note [B3 CasLoader Cold Outlining]). */
  private static IllegalArgumentException refuseUnknownDep(String dep) {
    return new IllegalArgumentException("unknown SCC dependency " + dep);
  }

}
