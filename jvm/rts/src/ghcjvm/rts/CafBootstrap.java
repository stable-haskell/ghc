// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.CallSite;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.lang.invoke.MutableCallSite;
import java.util.Collections;
import java.util.Map;
import java.util.Set;
import java.util.WeakHashMap;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.atomic.AtomicLong;

/**
 * Bootstrap for top-level CAF (constant applicative form) loads (Wave 22B,
 * ADR 0012 §1a, ADR 0013 L4/L5, INV-RTS-003).
 *
 * <p>On {@code invokedynamic CafBootstrap(unit, module, symbol)()Object} the
 * bootstrap creates a {@link CafSite} initially targeting {@link #slowGet}
 * (or a manifest constant when the cell already holds a sealable value).
 * The site registers itself so {@link Linker#resetCafSites} can unseal every
 * site when a unit is re-initialized. {@link #slowGet} resolves the cell
 * from {@link CafRegistry} and seals the site to a constant only after the
 * {@link Thunk} has published a final WHNF value; while the thunk is
 * {@link Thunk#UNEVALUATED} or {@link Thunk#BLACKHOLE} (or reverts there via
 * async {@code throwTo} owner-death) the site keeps returning the cell, so
 * callers run the standard {@link Thunk} claim/black-hole/update state
 * machine and never observe a sticky failure (ADR 0013 L5, INV-RTS-003: no
 * {@code <clinit>} anywhere on this path, and no {@code CONSTANT_Dynamic}
 * caching of a bootstrap exception per JVMS §5.4.3.6).
 *
 * <p>Guest classes reach this bootstrap only through {@code invokedynamic}
 * sites the compiler emits behind {@code -Dghcjvm.codegen.cafBootstrap=true}
 * and {@link Loader} allowlists (integer/String-only static args).
 */
public final class CafBootstrap {
  /** Bootstrap method names the loader allowlists (ADR 0012 §1a). */
  public static final Set<String> ALLOWED_BOOTSTRAPS = Set.of("bootstrap");

  /** The exact bootstrap descriptor {@link Loader} allowlists. */
  public static final String BOOTSTRAP_DESC =
      "(Ljava/lang/invoke/MethodHandles$Lookup;Ljava/lang/String;"
          + "Ljava/lang/invoke/MethodType;Ljava/lang/String;Ljava/lang/String;"
          + "Ljava/lang/String;)Ljava/lang/invoke/CallSite;";

  /** The exact call-site type Codegen emits: {@code ()Object}. */
  public static final MethodType CALLSITE_TYPE = MethodType.methodType(Object.class);

  /*
   * Note [Lazy Bootstrap Handles]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The slow-path handle below used to resolve in this class's static
   * initializer, pulling `java.lang.invoke` (`MethodHandles.findStatic`,
   * `MethodType` interning, lambda-form linkage) into class
   * initialization of every image that merely LOADS `CafBootstrap` —
   * including `--link-only` and no-CAF programs that never link a CAF
   * call site. The handle is now resolved once on first CAF link
   * instead: class initialization stays a trivial field setup, and the
   * first `bootstrap`/`slowGet` in the image pays the same single
   * lookup the eager shape paid. Deliberately holder-free (a plain
   * static plus a synchronized fill): no new class files, values and
   * fences are identical, and the Leyden training turn
   * (`AotWarmupMain.trainRts`) exercises the fill so record runs keep
   * it compiled.
   *
   * Note [Caf Keyed Slow Path and Fused Seal Peek]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Every `invokedynamic` CAF load used to bind four slow-path arguments
   * (`site, unit, module, symbol`) and re-concatenate `module + "." +
   * symbol` on every miss, then read the thunk slot twice (`stateAcquire`
   * plus `payload`: two polls, two fences). The keyed shape below binds
   * one precomputed key per site (concatenated once in `CafSite`), so a
   * miss does zero string allocation and one registry probe, and seals
   * through one fused `payloadIfIndirect` acquire (See Note [Fused
   * Indirection Peek] in Thunk) with verdicts identical to the old pair
   * (non-indirection slots answer null and return the cell; only
   * `Con`/`Pap` seal). Steady state is unchanged: a sealed site's target
   * is a `MethodHandles.constant`, so hot reads are a constant load with
   * no thunk entry and no indirection. The claim/black-hole/update
   * machine, owner-death revert and retry, and `INV-RTS-003` (no
   * `<clinit>`, no sticky failure) are untouched.
   */

  /** Lazily resolved slow-path handle (See Note [Lazy Bootstrap Handles]). */
  private static volatile MethodHandle slowGetHandle;

  /** The slow-path handle, resolved once per image on first CAF link. */
  private static MethodHandle slowGetHandle() {
    MethodHandle handle = slowGetHandle;
    if (handle == null) {
      handle = resolveSlowGetHandle();
    }
    return handle;
  }

  /**
   * Lazily resolved keyed slow-path handle over the precomputed registry
   * key, bound once per site instead of the old four-argument shape.
   * See Note [Caf Keyed Slow Path and Fused Seal Peek].
   */
  private static volatile MethodHandle slowGetKeyedHandle;

  /** The keyed slow-path handle, resolved once per image on first CAF link. */
  private static MethodHandle slowGetKeyedHandle() {
    MethodHandle handle = slowGetKeyedHandle;
    if (handle == null) {
      handle = resolveSlowGetKeyedHandle();
    }
    return handle;
  }

  /*
   * Note [Link Failure Is Never Class-Init Poison]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * A `findStatic` miss below means this image's `CafBootstrap` shape
   * drifted, not that the class failed to initialize: the failure is
   * therefore a per-link `BootstrapMethodError` (a `LinkageError`, which
   * the JVM treats as a retryable link refusal), never an
   * `ExceptionInInitializerError` (which would stickily poison
   * `CafBootstrap` for the rest of the process and misreport a link
   * problem as class-init failure). Both builders below chain the
   * cause and stay cold/off the link path (INV-RTS-003).
   */

  /** Synchronized fill behind {@link #slowGetKeyedHandle} (runs once per image). */
  private static synchronized MethodHandle resolveSlowGetKeyedHandle() {
    if (slowGetKeyedHandle == null) {
      try {
        slowGetKeyedHandle =
            MethodHandles.lookup()
                .findStatic(
                    CafBootstrap.class,
                    "slowGetKeyed",
                    MethodType.methodType(Object.class, CafSite.class, String.class));
      } catch (ReflectiveOperationException e) {
        throw refuseSlowHandle("slowGetKeyed", e);
      }
    }
    return slowGetKeyedHandle;
  }

  /**
   * Cold link refusal (See Note [Link Failure Is Never Class-Init Poison];
   * {@link BootstrapMethodError} is `java.lang`, no import needed).
   */
  private static BootstrapMethodError refuseSlowHandle(String which, ReflectiveOperationException e) {
    return new BootstrapMethodError("CafBootstrap: cannot resolve slow path " + which, e);
  }

  /** Synchronized fill behind {@link #slowGetHandle} (runs once per image). */
  private static synchronized MethodHandle resolveSlowGetHandle() {
    if (slowGetHandle == null) {
      try {
        slowGetHandle =
            MethodHandles.lookup()
                .findStatic(
                    CafBootstrap.class,
                    "slowGet",
                    MethodType.methodType(
                        Object.class, CafSite.class, String.class, String.class, String.class));
      } catch (ReflectiveOperationException e) {
        throw refuseSlowHandle("slowGet", e);
      }
    }
    return slowGetHandle;
  }

  /**
   * Registered live sites (weak keys: a collected call site never survives
   * here; values are the site itself, alive exactly while reachable from its
   * class). Guarded by its own monitor.
   */
  private static final Set<CafSite> SITES =
      Collections.synchronizedSet(Collections.newSetFromMap(new WeakHashMap<>()));

  /**
   * Wave 22B batch-seal queue (TODO:174): seals queued here have already
   * published their constant target via {@code setTarget} (immediately
   * visible to new readers) but still need one {@code MutableCallSite.syncAll}
   * safepoint fence before C2/Graal may treat every queued site as a stable
   * constant. {@link #flushPendingSeals} fires a single batched fence for the
   * whole queue at link-burst completion (see {@code Linker}) or a Dispatcher
   * boundary instead of one global fence per sealed CAF.
   */
  private static final Set<CafSite> PENDING_SEALS = ConcurrentHashMap.newKeySet();

  /*
   * Note [W305 Caf Key Unit Binding]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The registry key stays the legacy bare `module + "." + symbol` bytes
   * the Linker registers, but the bootstrap receives the owning unit and
   * previously discarded it: two units carrying the same bare module
   * bootstrapped one key and silently sealed both sites to the first
   * unit's cell (cross-unit CAF aliasing). Linker refuses exactly this
   * ambiguity for linker-driven registration (exactCafKey); guest indy
   * sites now refuse it too. The first non-empty unit to bootstrap a key
   * binds it for the current reset generation ({@link #resetAll} clears
   * the bindings with the unseal generation); a different non-empty unit
   * for the same key is a BootstrapMethodError. An empty unit is
   * unspecified and never binds or conflicts.
   */
  private static final ConcurrentHashMap<String, String> KEY_UNITS = new ConcurrentHashMap<>();

  /** Monotonic count of sealed sites (initial-linkage + slow-path seals). */
  private static final AtomicLong SEAL_COUNT = new AtomicLong();

  /**
   * Wave 33D: thread-safe demand-materialization hook armed by {@link
   * Linker} while cold shards are deferred. A CAF-cell load that misses
   * runs the hook and retries once, so a first touch of a deferred
   * module's cell materializes it without an explicit {@link
   * Linker#materializeAuxiliary} call. Fail-closed like the {@code
   * MallocOps} hook: hook failures propagate loudly and the miss still
   * refuses when nothing materialized.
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
   * Cold demand-hook refusal, outlined (See Note [B3 Thunk CAF
   * Cold-Format Outlining] in {@link Thunk}): keeps the string assembly
   * off the miss path. Never returns normally.
   */
  private static IllegalStateException refuseDemandHook(Exception e) {
    return new IllegalStateException("REFUSED: " + e.getMessage(), e);
  }

  /**
   * Reentrancy guard for the demand hook: materialization publishes
   * cells back through {@link CafRegistry}, which must not re-enter the
   * hook on the same thread.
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
      throw refuseDemandHook(e);
    } finally {
      IN_DEMAND_HOOK.set(Boolean.FALSE);
    }
  }

  private CafBootstrap() {}

  /** Whether the compiler may emit {@code CafBootstrap} call sites. */
  public static boolean isEnabled() {
    return Boolean.getBoolean("ghcjvm.codegen.cafBootstrap");
  }

  /**
   * Link a CAF call site. Static args are {@code (unit, module, symbol)}; the
   * registry key is {@code module + "." + symbol}, mirroring
   * {@code Linker.cafKey}. When the resident cell already holds a sealable
   * manifest value the site seals immediately; otherwise it targets the
   * keyed slow path and seals on first use after evaluation completes.
   */
  public static CallSite bootstrap(
      MethodHandles.Lookup lookup,
      String name,
      MethodType type,
      String unit,
      String module,
      String symbol)
      throws BootstrapMethodError {
    if (!CALLSITE_TYPE.equals(type)) {
      throw rejectBootstrapType(type);
    }
    if (unit == null || module == null || symbol == null) {
      throw rejectBootstrapNull();
    }
    // W305: bind the key to its first non-empty unit (See Note [W305 Caf
    // Key Unit Binding]); a conflicting unit refuses before any site is
    // registered or sealed.
    if (!unit.isEmpty()) {
      String key = slowKey(module, symbol);
      String bound = KEY_UNITS.putIfAbsent(key, unit);
      if (bound != null && !bound.equals(unit)) {
        throw rejectUnitAlias(key, bound, unit);
      }
    }
    CafSite site = new CafSite(type, unit, module, symbol);
    register(site);
    // The key is concatenated once in the site, never rebuilt per miss.
    // See Note [Caf Keyed Slow Path and Fused Seal Peek].
    Object cell = CafRegistry.lookup(site.key);
    if (isSealableCell(cell)) {
      // No thread has observed this CallSite yet (it is returned to the
      // linker below), so publishing the constant target needs no
      // MutableCallSite.syncAll global fence: fire zero safepoints during
      // class-link bursts instead of $N$ per-CAF fences.
      site.sealWithoutFence(cell);
    }
    return site;
  }

  /** Cold bootstrap refusal builder: keeps {@link #bootstrap} compact. */
  private static BootstrapMethodError rejectBootstrapType(MethodType type) {
    return new BootstrapMethodError(
        "CafBootstrap call-site type must be " + CALLSITE_TYPE + ", got " + type);
  }

  /** Cold cross-unit alias refusal (See Note [W305 Caf Key Unit Binding]). */
  private static BootstrapMethodError rejectUnitAlias(String key, String bound, String unit) {
    return new BootstrapMethodError(
        "CafBootstrap: CAF "
            + key
            + " carries unit "
            + unit
            + " but the key is already bound to unit "
            + bound
            + "; refusing ambiguous unit-less CAF alias");
  }

  /** Cold bootstrap refusal builder: keeps {@link #bootstrap} compact. */
  private static BootstrapMethodError rejectBootstrapNull() {
    return new BootstrapMethodError("CafBootstrap requires (unit, module, symbol)");
  }

  /** Cold miss refusal builder: keeps {@link #slowGetKeyed} concat-free. */
  private static IllegalStateException missingCell(String key) {
    return new IllegalStateException("CafBootstrap: no CAF cell for " + key);
  }

  /*
   * Note [B3 Caf Closure Inline Budget]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The already-evaluated fast path (a sealed site's `MethodHandles.constant`
   * target, reached without entering this class) carries no code at all;
   * the miss path here ({@link #slowGetKeyed}) must stay a straight-line
   * two-probe plus one fused seal peek with zero `invokedynamic` string
   * concatenation, so C2 keeps it inlined at every CAF load (see Note [B3
   * Caf Closure Inline Budget] in {@link Pap}). The back-compatibility
   * four-argument entry and the per-site key materialization share the
   * single cold key builder below; the registry key bytes are identical
   * (`module + "." + symbol`), only the concatenation site moved.
   * INV-RTS-003 (no `<clinit>`, no sticky failure) is untouched.
   */

  /** Cold registry-key builder (See Note [B3 Caf Closure Inline Budget]). */
  private static String slowKey(String module, String symbol) {
    return module + "." + symbol;
  }

  /**
   * A CAF call site. Starts on the slow path and seals to a constant once
   * (and only once) its thunk publishes a final WHNF value; {@link
   * Linker#resetCafSites} returns it to the slow path.
   */
  public static final class CafSite extends MutableCallSite {
    private final String unit;
    private final String module;
    private final String symbol;
    /** Precomputed {@code module + "." + symbol} registry key (See Note [Caf Keyed Slow Path and Fused Seal Peek]). */
    final String key;
    private final MethodHandle slow;

    CafSite(MethodType type, String unit, String module, String symbol) {
      super(type);
      this.unit = unit;
      this.module = module;
      this.symbol = symbol;
      this.key = slowKey(module, symbol);
      this.slow = MethodHandles.insertArguments(slowGetKeyedHandle(), 0, this, key);
      setTarget(slow);
    }

    /**
     * Seal to a constant. The target publishes immediately (new readers see
     * the constant); the global fence is deferred to {@link
     * CafBootstrap#flushPendingSeals}, which fires one batched {@code
     * syncAll} for the whole seal burst. Correct without an immediate fence:
     * any reader that reached the site before the flush still runs {@link
     * CafBootstrap#slowGet} on the published WHNF value and returns the
     * identical object.
     */
    void seal(Object value) {
      setTarget(MethodHandles.constant(Object.class, value));
      SEAL_COUNT.incrementAndGet();
      PENDING_SEALS.add(this);
    }

    /**
     * Initial-linkage seal (see {@link CafBootstrap#bootstrap}): no thread
     * has observed this site yet, so no fence is needed at all — neither an
     * immediate {@code syncAll} nor a queued one.
     */
    void sealWithoutFence(Object value) {
      setTarget(MethodHandles.constant(Object.class, value));
      SEAL_COUNT.incrementAndGet();
    }

    /**
     * Return to the slow path. No fence here: {@link CafBootstrap#resetAll}
     * fires one batched {@code syncAll} for the whole unseal generation.
     */
    void resetToSlow() {
      setTarget(slow);
      PENDING_SEALS.remove(this);
    }
  }

  /**
   * Back-compatibility entry for the four-argument slow path: delegates to
   * {@link #slowGetKeyed} over the precomputed key. New sites bind the
   * keyed shape directly. See Note [Caf Keyed Slow Path and Fused Seal Peek].
   */
  static Object slowGet(CafSite site, String unit, String module, String symbol) {
    return slowGetKeyed(site, slowKey(module, symbol));
  }

  /**
   * Resolve one CAF load over the site's precomputed registry key. Returns
   * the cell while its thunk is unevaluated, black-holed, suspended, or
   * published to a non-sealable carrier (raise closure, {@link ApStack},
   * {@link ByteArray}); seals to and returns the final value only for
   * {@link Con}/{@link Pap} WHNF. The seal peek is one fused {@link
   * Thunk#payloadIfIndirect} acquire instead of the old
   * {@code stateAcquire}+{@code payload} pair, with identical verdicts
   * (See Note [Caf Keyed Slow Path and Fused Seal Peek]).
   */
  static Object slowGetKeyed(CafSite site, String key) {
    Object cell = CafRegistry.lookup(key);
    if (cell == null) {
      // Wave 33D: first touch of a deferred module's cell materializes
      // the cold set, then retries once; a settled universe (or an
      // unknown cell) refuses exactly as before.
      runDemandHook(site.module);
      cell = CafRegistry.lookup(key);
    }
    if (cell == null) {
      throw missingCell(key);
    }
    if (cell instanceof Thunk t) {
      Object v = t.payloadIfIndirect();
      if (v != null && isSealableValue(v)) {
        site.seal(v);
        return v;
      }
      return cell;
    }
    if (isSealableValue(cell)) {
      site.seal(cell);
      return cell;
    }
    return cell;
  }

  /** A cell already holding a manifest constant (not a thunk). */
  private static boolean isSealableCell(Object cell) {
    return cell != null && !(cell instanceof Thunk) && isSealableValue(cell);
  }

  /**
   * Only manifest value closures seal: {@link Con} and {@link Pap}
   * (functions). A published {@link Thunk} (shared indirection), raise
   * closure (sync failure carrier), {@link ApStack} (async suspension), or
   * {@link ByteArray} never seals, so owner-death revert and retry keep
   * working through the standard state machine.
   */
  static boolean isSealableValue(Object v) {
    return v instanceof Con || v instanceof Pap;
  }

  static void register(CafSite site) {
    SITES.add(site);
  }

  /** Unseal every live site back to the slow path (unit re-initialization). */
  public static void resetAll() {
    CafSite[] snapshot;
    synchronized (SITES) {
      snapshot = SITES.toArray(new CafSite[0]);
    }
    for (CafSite site : snapshot) {
      site.resetToSlow();
    }
    // Batched fence: one syncAll for the whole unseal generation so C2/Graal
    // observe a single safepoint instead of one per site.
    if (snapshot.length > 0) {
      MutableCallSite.syncAll(snapshot);
    }
    PENDING_SEALS.clear();
    // W305: unit bindings are per-reset-generation (See Note [W305 Caf
    // Key Unit Binding]); the re-initialized generation rebinds on its
    // first bootstrap of each key.
    KEY_UNITS.clear();
  }

  /**
   * Fire one batched {@code MutableCallSite.syncAll} for every seal queued
   * since the last flush (or reset). Called at {@code Linker} link-burst
   * completion; Dispatcher boundaries may call it at their safe points.
   * Returns the number of sites fenced.
   */
  public static int flushPendingSeals() {
    CafSite[] pending = PENDING_SEALS.toArray(new CafSite[0]);
    // Elementwise drain instead of removeAll(List.of(...)): no wrapper-list
    // allocation on the link-burst path.
    for (CafSite site : pending) {
      PENDING_SEALS.remove(site);
    }
    if (pending.length > 0) {
      MutableCallSite.syncAll(pending);
    }
    return pending.length;
  }

  /** Monotonic count of sealed sites (TODO:174 seal counter). */
  public static long sealCountForTest() {
    return SEAL_COUNT.get();
  }

  /** Test seam: number of seals still awaiting a batched fence. */
  public static int pendingSealCountForTest() {
    return PENDING_SEALS.size();
  }

  /** Test seam: whether the site's target is a sealed constant. */
  public static boolean isSealedForTest(CallSite site) {
    if (!(site instanceof CafSite)) {
      return false;
    }
    return ((CafSite) site).slow != site.getTarget();
  }

  /** Test seam: number of live registered sites. */
  public static int registeredSiteCountForTest() {
    synchronized (SITES) {
      return SITES.size();
    }
  }

  /** Test seam: clear registry state (test isolation; Linker owns production reset). */
  static void resetForTest() {
    resetAll();
    synchronized (SITES) {
      SITES.clear();
    }
    PENDING_SEALS.clear();
  }
}
