// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.MethodHandles;
import java.util.Set;
import java.util.concurrent.ConcurrentHashMap;

/**
 * Compile-time {@code CONSTANT_Dynamic} bootstrap for settled immutable
 * descriptors only (Wave 22B, ADR 0012 §1a, INV-RTS-003).
 *
 * <p>When {@code -Dghcjvm.codegen.linkerCondy=true}, the compiler emits
 * {@code ldc} of a {@code CONSTANT_Dynamic} entry for known settled
 * immutables instead of an {@code aload_0; getfield infos|cons|statics;
 * const k; aaload} indirection, letting HotSpot C2 / Graal constant-fold the
 * resolved reference directly:
 *
 * <ul>
 *   <li>{@link Info} tables ({@code cons[]} / {@code infos[]} descriptors)
 *       resolve through the link-published {@link #INFOS} table.</li>
 *   <li>Nullary constructor values ({@link Con} singletons) and manifest
 *       non-CAF statics resolve through the link-published {@link #VALUES}
 *       table. The published object is the exact object the array path
 *       delivers, so sharing is identical on both paths.</li>
 * </ul>
 *
 * <p>Mutable CAFs are NEVER resolved here (INV-RTS-003): per JVMS §5.4.3.6 a
 * {@code CONSTANT_Dynamic} bootstrap exception is cached permanently in the
 * constant pool, which would stick an async {@code throwTo} {@code L4}/{@code
 * L5} abort as a poisoned constant. All mutable CAFs route exclusively
 * through {@link CafBootstrap} ({@code invokedynamic} {@code
 * MutableCallSite} running the standard {@link Thunk} claim/black-hole /
 * {@code UpdateFrame} machine until WHNF settles). This class consults no
 * {@link CafRegistry} and publishes no thunk cells; a CAF symbol simply has
 * no entry and refuses fail-closed.
 *
 * <p>Guest classes reach this bootstrap only through {@code
 * CONSTANT_Dynamic} entries the compiler emits behind the flag and {@link
 * Loader} allowlists (exact descriptor, integer/String-only static args,
 * value type in {@code Object}/{@code Con}/{@code Info}). Guest classes
 * still emit zero {@code <clinit>}. The on-disk {@code .class} bytes stay
 * 100% immutable (no load-time rewrite), preserving JDK 25 Leyden
 * {@code -XX:AOTCache} hit rate.
 *
 * <p>Wave 41 (iso-w41-03) hot-edge {@code CONSTANT_Dynamic} cross-module
 * linkage (See Note [Hot-Edge CONSTANT_Dynamic Cross-Module Linkage]):
 * the compiler's per-compilation {@code -fcondy-cross-module} flag selects
 * hot cross-module {@code Info} / singleton {@code Con.C0} loads for this
 * exact bootstrap (3-{@code String} {@code (unit, module, symbol)} static
 * args, allowlisted value types only), strictly separate from {@code
 * CasLinkBootstrap} (1-int {@code depSlot}, ADR 0031): AOT/JAR classes
 * never flow through CAS hidden-class paths and CAS classes never land
 * in {@link #VALUES} / {@link #INFOS}. Unknown triples, wrong value
 * types, and missing entries refuse fail-closed with {@code
 * BootstrapMethodError}; callers fall back to the array path (never a
 * silent wrong symbol).
 */

/*
 * Note [Hot-Edge CONSTANT_Dynamic Cross-Module Linkage]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * Wave 41 iso-w41-03: hot cross-module settled-immutable loads resolve
 * through this bootstrap with the existing Wave 22B shape (3-`String`
 * `(unit, module, symbol)` static args, value type `Object`/`Con`/`Info`
 * only). Strict AOT/JAR vs `--eval-cas` separation: `CasLinkBootstrap`
 * (1-int `depSlot`, hidden-class `classData`) is never consulted here
 * and this table never serves CAS classes, so weak hidden-class
 * Metaspace unloading stays intact. Canonical singleton identity (`==`)
 * holds because callers name the defining module's canonical singleton
 * symbol. Unknown triples and type mismatches throw
 * `BootstrapMethodError` (fail-closed); the compiler falls back to the
 * array load, capped per class at 256 hot condy slots and a 60,000 pool
 * ceiling. See Note [Hot-Edge CONSTANT_Dynamic Cross-Module Linkage] in
 * `Codegen`.
 */
public final class LinkerCondyBootstrap {
  /** Bootstrap method names the loader allowlists (ADR 0012 §1a). */
  public static final Set<String> ALLOWED_BOOTSTRAPS = Set.of("bootstrap");

  /** The exact bootstrap descriptor {@link Loader} allowlists. */
  public static final String BOOTSTRAP_DESC =
      "(Ljava/lang/invoke/MethodHandles$Lookup;Ljava/lang/String;Ljava/lang/Class;"
          + "Ljava/lang/String;Ljava/lang/String;Ljava/lang/String;)Ljava/lang/Object;";

  /**
   * Value types a condy site may carry. {@code Object} covers manifest
   * non-CAF statics; {@code Con} covers nullary constructor singletons;
   * {@code Info} covers constructor / block descriptors. No other type
   * resolves.
   */
  public static final Set<Class<?>> ALLOWED_TYPES = Set.of(Object.class, Con.class, Info.class);

  /** Link-published settled immutable values, keyed by canonical static symbol. */
  private static final ConcurrentHashMap<String, Object> VALUES = new ConcurrentHashMap<>();

  /**
   * Wave 33D: thread-safe demand-materialization hook armed by {@link
   * Linker} while cold shards are deferred. A condy miss (first Info
   * entry or module-singleton static-direct load for a deferred module)
   * runs the hook and retries once, so the touch materializes the cold
   * set without an explicit {@link Linker#materializeAuxiliary} call. A
   * present-but-wrongly-typed entry never runs the hook (fail-closed);
   * hook failures propagate loudly.
   */
  private static volatile java.util.function.Function<String, Boolean> demandMaterializer;

  /** Arm the demand hook (see {@link #demandMaterializer}). */
  public static void setDemandMaterializer(java.util.function.Function<String, Boolean> hook) {
    demandMaterializer = hook;
  }

  /** Disarm the demand hook; idempotent. */
  public static void clearDemandMaterializer() {
    demandMaterializer = null;
  }

  /**
   * Reentrancy guard for the demand hook: materialization republishes
   * the immutable tables, which must not re-enter the hook on the same
   * thread.
   */
  private static final ThreadLocal<Boolean> IN_DEMAND_HOOK =
      ThreadLocal.withInitial(() -> Boolean.FALSE);

  /**
   * Run the demand hook once for the missing owner module, fail-closed.
   * Absent hook is a no-op.
   */
  static void runDemandHook(String ownerModule) {
    if (Boolean.TRUE.equals(IN_DEMAND_HOOK.get())) {
      return;
    }
    java.util.function.Function<String, Boolean> hook = demandMaterializer;
    if (hook == null) {
      return;
    }
    IN_DEMAND_HOOK.set(Boolean.TRUE);
    try {
      hook.apply(ownerModule);
    } catch (RuntimeException e) {
      throw e;
    } catch (Error e) {
      throw e;
    } catch (Exception e) {
      // Cold hook-failure leg (See Note [Condy Cold-Refusal Outlining]).
      throw refuseHookFailed(e);
    } finally {
      IN_DEMAND_HOOK.set(Boolean.FALSE);
    }
  }

  /** Cold hook-failure refusal (never inlined hot). */
  private static IllegalStateException refuseHookFailed(Exception e) {
    return new IllegalStateException("REFUSED: " + e.getMessage(), e);
  }

  /** Link-published settled immutable descriptors, keyed by canonical static symbol. */
  private static final ConcurrentHashMap<String, Info> INFOS = new ConcurrentHashMap<>();

  private LinkerCondyBootstrap() {}

  /**
   * Whether the compiler may emit bulk {@code LinkerCondyBootstrap} condy entries
   * for {@code cons[]} / {@code infos[]} / {@code statics[]} settled immutables.
   *
   * <p>Opt-in ({@code default=false}, Gate-2 cold-start fix): enabled only with
   * {@code -Dghcjvm.codegen.linkerCondy=true}. Matches {@link CafBootstrap}
   * (opt-in via {@code -Dghcjvm.codegen.cafBootstrap=true}). The single
   * module-singleton condy behind {@code b<N>$sdirect} stays on its own
   * {@code ghcjvm.codegen.staticDirect} (default-on) flag in Codegen.
   */
  public static boolean isEnabled() {
    return Boolean.getBoolean("ghcjvm.codegen.linkerCondy");
  }

  /**
   * Publish a settled immutable value under its canonical symbol. Last link
   * wins: every {@link Linker} builds one canonical object per symbol and
   * validates genuine intra-program conflicts itself (constructor
   * described-two-ways refusal; per-link single interning), so a second
   * publication can only come from another link in the same JVM (sequential
   * test links, lazy shards, REPL-style re-link). Last-wins keeps the
   * array-path identity invariant per program — each program's condy sites
   * resolve to the object its own link published, the exact object its
   * array path delivers — where first-wins would serve a stale program's
   * object to a newer program, and refusal would fail every multi-link
   * JVM outright. Single-program production links publish once.
   */
  public static void publish(String symbol, Object value) {
    if (symbol == null || value == null) {
      throw new IllegalArgumentException("linker-condy symbol and value");
    }
    VALUES.put(symbol, value);
    // See Note [W288 FFI Condy Fast Binding]: a publication can shadow
    // the memoized symbol (last-wins), so the memo never outlives it.
    lastCondy = null;
  }

  /**
   * Publish a settled immutable descriptor under its canonical symbol.
   * Last link wins, for the same reason as {@link #publish}: per-link
   * {@link Linker} validation owns genuine conflicts, and sequential links
   * must each resolve their own canonical descriptors.
   */
  public static void publishInfo(String symbol, Info info) {
    if (symbol == null || info == null) {
      throw new IllegalArgumentException("linker-condy symbol and info");
    }
    INFOS.put(symbol, info);
    // See Note [W288 FFI Condy Fast Binding].
    lastCondy = null;
    // S3: every linked constructor descriptor flows through here; feed
    // link-current IS/IP/IN on to BigNatOps (no-op for other descriptors).
    BigNatOps.noteConstructorInfo(info);
    ListOps.notePublishedInfo(symbol, info);
  }

  /*
   * Note [Condy Single-Probe Fast Path]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Every settled-immutable condy site resolves once per class: the
   * historic shape probed both link-published tables (`VALUES`, then
   * `INFOS`) unconditionally, paying two concurrent-map probes even
   * when the first table already holds the entry the requested type
   * accepts. The fast path returns a first-table hit that satisfies the
   * requested type without touching the second table, for arbitrary
   * symbols (no workload-name, symbol, or constant special-casing). Probe
   * order is unchanged (`VALUES` before `INFOS`), so a symbol present
   * in both tables still resolves exactly as before for every
   * requested type; the demand-hook trigger (both tables miss) and
   * both fail-closed refusals are bit-identical.
   */

  /*
   * Note [Condy Cold-Refusal Outlining]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The hot condy site resolves once per class, so `bootstrap` stays on the
   * C2 `FreqInlineSize` fast path: two link-published table probes plus the
   * type/null gates, with zero string building. Every cold leg — the
   * demand-hook retry on a double miss, the wrong-type refusal, and the
   * unknown-symbol refusal — lives in the outlined helpers below, which
   * the hot method reaches only after both probes miss or mistype. Probe
   * order (`VALUES` before `INFOS`), the re-try-once discipline, and both
   * refusal wordings are bit-identical to the inline sequence.
   */

  /**
   * Note [W288 FFI Condy Fast Binding]: single-entry memo {@code {symbol,
   * type, value}} of the most recently resolved condy, published through
   * one volatile reference. Hot settled singletons resolve from many
   * classes; a memo hit costs one volatile read plus a symbol equals and
   * a Class identity check, skipping both concurrent-map probes. Only
   * successful hits are memoized (refusals stay fail-closed and
   * unmemoized) and every {@link #publish}/{@link #publishInfo}/
   * {@link #resetForTest} drops the memo, so a last-wins republication
   * can never serve the shadowed entry through it. Pure hint: a miss
   * falls through to the authoritative tables below.
   */
  private static volatile Object[] lastCondy;

  /** Identity form of {@link #ALLOWED_TYPES}: the exact three classes. */
  private static boolean isAllowedCondyType(Class<?> type) {
    return type == Object.class || type == Con.class || type == Info.class;
  }

  private static Object memoizeCondy(String symbol, Class<?> type, Object value) {
    lastCondy = new Object[] {symbol, type, value};
    return value;
  }

  /**
   * Resolve one manifest condy. Consults only the link-published immutable
   * tables ({@link #VALUES}, {@link #INFOS}); never the CAF registry, so a
   * mutable CAF symbol has no entry and refuses fail-closed instead of
   * caching a sticky failure (INV-RTS-003). A first-table hit already
   * satisfying the requested type returns without a second probe.
   * (See Note [Condy Single-Probe Fast Path] and Note [Condy
   * Cold-Refusal Outlining].)
   */
  public static Object bootstrap(
      MethodHandles.Lookup lookup,
      String name,
      Class<?> type,
      String unit,
      String module,
      String symbol)
      throws BootstrapMethodError {
    // Note [W288 FFI Condy Fast Binding]: identity gate replaces the
    // Set.contains hash probe (ALLOWED_TYPES holds exactly these three
    // Class objects, so the verdict is identical, null included).
    if (!isAllowedCondyType(type)) {
      throw refuseAllowedType(type);
    }
    if (unit == null || module == null || symbol == null) {
      // See Note [B3 Message Link Inline Budget] in Linker.
      throw refuseNullTriple();
    }
    // See Note [W288 FFI Condy Fast Binding]: memo check only after the
    // gates above, so a refused shape can never be served from it.
    Object[] memo = lastCondy;
    if (memo != null && type == memo[1] && symbol.equals(memo[0])) {
      return memo[2];
    }
    Object value = VALUES.get(symbol);
    if (value != null && type.isInstance(value)) {
      return memoizeCondy(symbol, type, value);
    }
    Info info = INFOS.get(symbol);
    if (info != null && type.isInstance(info)) {
      return memoizeCondy(symbol, type, info);
    }
    if (value == null && info == null) {
      // Wave 33D: first touch of a deferred module's settled immutable
      // materializes the cold set, then retries once; a settled universe
      // (or an unknown symbol) refuses exactly as before.
      // (See Note [Condy Cold-Refusal Outlining].)
      return missSlowPath(unit, module, symbol, type);
    }
    throw refuseWrongType(unit, module, symbol, type);
  }

  /**
   * Cold double-miss leg of {@link #bootstrap} (See Note [Condy
   * Cold-Refusal Outlining]): runs the demand hook once, retries both
   * tables exactly once, and refuses fail-closed on a settled miss.
   * A present-but-wrongly-typed entry never reaches here (the caller
   * throws {@link #refuseWrongType} instead), so a hook failure or a
   * post-hook hit keeps the exact historical behavior.
   */
  private static Object missSlowPath(String unit, String module, String symbol, Class<?> type) {
    runDemandHook(module);
    Object value = VALUES.get(symbol);
    if (value != null && type.isInstance(value)) {
      return memoizeCondy(symbol, type, value);
    }
    Info info = INFOS.get(symbol);
    if (info != null && type.isInstance(info)) {
      return memoizeCondy(symbol, type, info);
    }
    if (value != null || info != null) {
      throw refuseWrongType(unit, module, symbol, type);
    }
    throw refuseMissing(unit, module, symbol);
  }

  /** Cold wrong-allowed-type refusal of {@link #bootstrap} (never inlined hot). */
  private static BootstrapMethodError refuseAllowedType(Class<?> type) {
    return new BootstrapMethodError(
        "LinkerCondyBootstrap condy type must be one of " + ALLOWED_TYPES + ", got " + type);
  }

  /** Cold wrong-entry-type refusal of {@link #bootstrap} (never inlined hot). */
  private static BootstrapMethodError refuseWrongType(
      String unit, String module, String symbol, Class<?> type) {
    return new BootstrapMethodError(
        "LinkerCondyBootstrap: settled immutable for "
            + unit
            + "."
            + module
            + "."
            + symbol
            + " is not a "
            + type.getName());
  }

  /**
   * Cold null-triple refusal of {@link #bootstrap} (See Note [B3 Message
   * Link Inline Budget] in {@link Linker}): the hot condy entry keeps zero
   * {@code new} allocations on the success path, so this construction
   * lives here. Message byte-identical to the pre-B3 inline string.
   */
  private static BootstrapMethodError refuseNullTriple() {
    return new BootstrapMethodError("LinkerCondyBootstrap requires (unit, module, symbol)");
  }

  /** Cold unknown-symbol refusal of {@link #bootstrap} (never inlined hot). */
  private static BootstrapMethodError refuseMissing(String unit, String module, String symbol) {
    return new BootstrapMethodError(
        "LinkerCondyBootstrap: no settled immutable for " + unit + "." + module + "." + symbol);
  }

  /** Test seam: clear the link-published tables (test isolation). */
  public static void resetForTest() {
    VALUES.clear();
    INFOS.clear();
    // See Note [W288 FFI Condy Fast Binding].
    lastCondy = null;
    ListOps.resetPublishedInfoForTest();
  }

  /** Test seam: look up a published value without resolving a condy. */
  public static Object publishedValueForTest(String symbol) {
    return VALUES.get(symbol);
  }

  /** Test seam: look up a published descriptor without resolving a condy. */
  public static Info publishedInfoForTest(String symbol) {
    return INFOS.get(symbol);
  }
}
