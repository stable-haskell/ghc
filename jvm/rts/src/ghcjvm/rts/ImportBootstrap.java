// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.CallSite;
import java.lang.invoke.ConstantCallSite;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.lang.invoke.MutableCallSite;
import java.util.ArrayList;
import java.util.List;
import java.util.Set;
import java.util.concurrent.ConcurrentHashMap;

/**
 * Bootstrap for cross-module {@code $direct} {@code invokedynamic} sites
 * (ADR 0012 §1c, W17-1).
 *
 * <p>Each site carries the callee coordinates as static bootstrap constants
 * ({@code unit, module, symbol} strings plus an {@code int} arity) and the
 * scalar lane signature as its call-site type (for example
 * {@code (Fiber, long, Object) int}, identical to the matching
 * {@code Info.invokeDirect*} trampoline). Resolution goes exclusively
 * through the RTS-validated module export registration below: {@link Linker}
 * publishes every linked reachable {@code FUNCTION} binding's {@link Info},
 * keyed by {@code (unit, module, symbol)}. The guest {@code caller} lookup
 * is never used for class access beyond what the bootstrap linkage itself
 * requires: targets come from the registry ({@link Info} objects built by
 * the linker) or from {@link Info} trampolines, never from guest-supplied
 * {@code MethodHandle} constants (those are refused by {@link Loader}).
 *
 * <ul>
 *   <li>When the target {@code Info} is already registered and exposes a
 *       matching bound {@code b<label>$direct} handle whose type equals the
 *       call-site type exactly, the site binds a {@link ConstantCallSite} to
 *       that handle: C2/Graal inlines straight across separately compiled
 *       JARs with zero {@code Info} indirection and zero
 *       {@code switch(label)} dispatch.</li>
 *   <li>When the target module registers after the caller links, or the
 *       target exposes no compatible {@code $direct} entry, the site links a
 *       {@link MutableCallSite} whose fallback transitions <em>at most
 *       once</em> to a frozen handle: the bound {@code $direct} handle once
 *       a compatible target initializes, otherwise a bound
 *       {@code Info.invokeDirect*} trampoline of the same lane shape (which
 *       runs the callee's {@code Code.runDirect*} override, falling back to
 *       register materialization plus {@code run} exactly like the legacy
 *       path). Non-{@code FUNCTION} targets and lane mismatches refuse
 *       fail-closed.</li>
 * </ul>
 *
 * <p>Only the {@code Loader}-validated shape below is reachable from guest
 * code: owner {@code ghcjvm.rts.ImportBootstrap}, name {@code bootstrap},
 * the exact descriptor {@link #BOOTSTRAP_DESC}, and exactly four static
 * arguments ({@code String, String, String, Integer}). No guest-supplied
 * {@code MethodHandle}, {@code MethodType}, {@code Class}, or
 * {@code Dynamic} constant can reach this bootstrap.
 */
public final class ImportBootstrap {
  /** Bootstrap methods the loader allowlists (ADR 0012 §1c, W17-1). */
  public static final Set<String> ALLOWED_BOOTSTRAPS = Set.of("bootstrap", "bootstrapUnboxed");

  /**
   * The one exact bootstrap descriptor, mirrored by the compiler
   * ({@code ImportDirectLowering.MT_IMPORT_BSM}) and allowlisted in
   * {@link Loader}.
   */
  public static final String BOOTSTRAP_DESC =
      "(Ljava/lang/invoke/MethodHandles$Lookup;Ljava/lang/String;Ljava/lang/invoke/MethodType;Ljava/lang/String;Ljava/lang/String;Ljava/lang/String;I)Ljava/lang/invoke/CallSite;";

  private ImportBootstrap() {}

  // ------------------------------------------------------- export registration

  /** Registry key: {@code unit + "\0" + module + "\0" + symbol}. */
  private static String key(String unit, String module, String symbol) {
    return unit + "\0" + module + "\0" + symbol;
  }

  private static final ConcurrentHashMap<String, Info> REGISTRY = new ConcurrentHashMap<>();

  /** Sites frozen to a direct or trampoline target (at-most-once transition). */
  private static final Set<MutableCallSite> FROZEN =
      ConcurrentHashMap.newKeySet();

  /**
   * Publish one linked reachable {@code FUNCTION} binding's {@link Info}.
   * Called by {@link Linker} after link validation; overwrites any earlier
   * entry for the same coordinates (a re-link replaces the entry).
   */
  public static void register(String unit, String module, String symbol, Info info) {
    if (unit == null || module == null || symbol == null || info == null) {
      throw new NullPointerException("ImportBootstrap.register null coordinate");
    }
    REGISTRY.put(key(unit, module, symbol), info);
  }

  /** Look up one registered export, or null when absent. */
  public static Info lookup(String unit, String module, String symbol) {
    if (unit == null || module == null || symbol == null) {
      return null;
    }
    return REGISTRY.get(key(unit, module, symbol));
  }

  /**
   * Drop every registration. Test-only: the production linker only ever
   * adds entries. Lets differential checks isolate module universes that
   * reuse coordinates in one JVM.
   */
  public static void resetForTests() {
    REGISTRY.clear();
    FROZEN.clear();
  }

  /**
   * Wave 33E-P2 fix: thread-safe demand-materialization hook armed by
   * {@link Linker} while cold shards are deferred. A {@code $direct} miss
   * for a deferred module runs the hook and retries once, so the first
   * cross-module call into a deferred wave materializes that wave without
   * an explicit {@link Linker#materializeAuxiliary} call. Fail-closed
   * like the {@code CafBootstrap} hook: hook failures propagate loudly
   * and the miss still refuses when nothing materialized.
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
   * Reentrancy guard for the demand hook: materialization publishes
   * exports back through {@link Linker}, which must not re-enter the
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
      throw new IllegalStateException("REFUSED: " + e.getMessage(), e);
    } finally {
      IN_DEMAND_HOOK.set(Boolean.FALSE);
    }
  }

  /**
   * Look up one registered export, demand-materializing its owner wave
   * on a miss and retrying once. A settled universe (or an unknown
   * owner) returns null exactly as before.
   */
  private static Info lookupWithDemand(String unit, String module, String symbol) {
    Info target = lookup(unit, module, symbol);
    if (target == null) {
      runDemandHook(module);
      target = lookup(unit, module, symbol);
    }
    return target;
  }

  // ------------------------------------------------------------- linking

  /**
   * Link one cross-module {@code $direct} site.
   *
   * @param caller the guest lookup (never used for class access)
   * @param name the invocation name (observational only; coordinates ride
   *     the static arguments)
   * @param type the scalar lane signature, {@code (Fiber, words..,
   *     refs..) int}
   * @param unit the callee's unit
   * @param module the callee's module
   * @param symbol the callee's symbol (unqualified binding name)
   * @param arity the call-site arity (validated non-negative; binding is
   *     gated on exact {@link MethodType} equality, so void-formal skew
   *     cannot mislink)
   */
  public static CallSite bootstrap(
      MethodHandles.Lookup caller,
      String name,
      MethodType type,
      String unit,
      String module,
      String symbol,
      int arity) {
    if (type == null || unit == null || unit.isEmpty() || module == null || module.isEmpty()
        || symbol == null || symbol.isEmpty() || arity < 0) {
      throw new IllegalArgumentException("REFUSED: malformed ImportBootstrap site");
    }
    checkSiteType(type);
    Info target = lookup(unit, module, symbol);
    if (target != null && target.kind == Abi.FUNCTION) {
      int[] lanes = siteLanes(type);
      if (target.wordArgs == lanes[0] && target.refArgs == lanes[1]) {
        MethodHandle direct = target.directEntry();
        if (direct != null && direct.type().equals(type)) {
          return new ConstantCallSite(direct);
        }
        MethodHandle trampoline = trampoline(target, lanes[0], lanes[1], type);
        if (trampoline != null) {
          return new ConstantCallSite(trampoline);
        }
      }
      throw new LinkageError("REFUSED: ImportBootstrap " + unit + "." + module + "." + symbol
          + " has no compatible $direct entry for call-site type " + type);
    }
    if (target != null) {
      throw new LinkageError("REFUSED: ImportBootstrap " + unit + "." + module + "." + symbol
          + " is not a FUNCTION entry");
    }
    // Registered after the caller links (or never): a MutableCallSite whose
    // per-shape fallback relinks on every call until it can freeze.
    MutableCallSite site = new MutableCallSite(type);
    site.setTarget(fallbackHandle(site, lanesOf(type), unit, module, symbol, arity));
    return site;
  }

  /** Validate the call-site shape: {@code (Fiber, longs.., Objects..) int}. */
  private static void checkSiteType(MethodType type) {
    if (type.returnType() != int.class) {
      throw new IllegalArgumentException("REFUSED: ImportBootstrap site must return int");
    }
    if (type.parameterCount() < 1 || type.parameterType(0) != Fiber.class) {
      throw new IllegalArgumentException("REFUSED: ImportBootstrap site must lead with Fiber");
    }
    lanesOf(type);
  }

  /** Count (words, refs) lanes of a validated site type. */
  private static int[] lanesOf(MethodType type) {
    int words = 0;
    int refs = 0;
    for (int i = 1; i < type.parameterCount(); i++) {
      Class<?> p = type.parameterType(i);
      if (p == long.class) {
        words++;
      } else if (p == Object.class) {
        refs++;
      } else {
        throw new IllegalArgumentException(
            "REFUSED: ImportBootstrap site takes only long/Object lanes, not " + p);
      }
    }
    return new int[] {words, refs};
  }

  /** Alias kept for the link path (checked once, reused by the fallback). */
  private static int[] siteLanes(MethodType type) {
    return lanesOf(type);
  }

  /**
   * Bind the {@code Info.invokeDirect*} trampoline of one lane shape to a
   * registered target, or null when the shape has no trampoline.
   */
  private static MethodHandle trampoline(Info target, int words, int refs, MethodType type) {
    String name = invokeDirectName(words, refs);
    if (name == null) {
      return null;
    }
    try {
      MethodHandle h = MethodHandles.lookup().findVirtual(Info.class, name, type);
      return h.bindTo(target);
    } catch (ReflectiveOperationException | RuntimeException | LinkageError e) {
      return null;
    }
  }

  /**
   * The {@code Info.invokeDirect*} trampoline name for a scalar shape, or
   * null outside the lane table. Mirrors the compiler's lane shapes: the
   * bound handle has exactly the call-site type.
   */
  private static String invokeDirectName(int words, int refs) {
    if (words == 0 && refs == 0) {
      return "invokeDirect0";
    }
    if (refs == 0 && words >= 1 && words <= 3) {
      return "invokeDirectW" + words;
    }
    if (words == 0 && refs >= 1 && refs <= 3) {
      return "invokeDirectR" + refs;
    }
    if (words == 1 && refs == 1) {
      return "invokeDirectW1R1";
    }
    if (words == 2 && refs == 1) {
      return "invokeDirectW2R1";
    }
    if (words == 1 && refs == 2) {
      return "invokeDirectW1R2";
    }
    return null;
  }

  // ------------------------------------------------- lazy / fallback linkage

  /**
   * Build the initial fallback target for one not-yet-registered site. The
   * fallback retries the registry on every call (covering targets whose
   * module registers after the caller links) and freezes the site at most
   * once: to the bound {@code $direct} handle when a compatible target
   * initializes, otherwise to the bound {@code Info.invokeDirect*}
   * trampoline. Non-{@code FUNCTION} targets and lane mismatches refuse
   * fail-closed on the calling thread.
   */
  private static MethodHandle fallbackHandle(
      MutableCallSite site, int[] lanes, String unit, String module, String symbol, int arity) {
    try {
      return switch (lanes[0] * 10 + lanes[1]) {
        case 0 -> bindFallback("fallback00",
            MethodType.methodType(int.class, MutableCallSite.class, String.class, String.class,
                String.class, int.class, Fiber.class),
            site, unit, module, symbol, arity);
        case 10 -> bindFallback("fallback10",
            MethodType.methodType(int.class, MutableCallSite.class, String.class, String.class,
                String.class, int.class, Fiber.class, long.class),
            site, unit, module, symbol, arity);
        case 20 -> bindFallback("fallback20",
            MethodType.methodType(int.class, MutableCallSite.class, String.class, String.class,
                String.class, int.class, Fiber.class, long.class, long.class),
            site, unit, module, symbol, arity);
        case 30 -> bindFallback("fallback30",
            MethodType.methodType(int.class, MutableCallSite.class, String.class, String.class,
                String.class, int.class, Fiber.class, long.class, long.class, long.class),
            site, unit, module, symbol, arity);
        case 1 -> bindFallback("fallback01",
            MethodType.methodType(int.class, MutableCallSite.class, String.class, String.class,
                String.class, int.class, Fiber.class, Object.class),
            site, unit, module, symbol, arity);
        case 2 -> bindFallback("fallback02",
            MethodType.methodType(int.class, MutableCallSite.class, String.class, String.class,
                String.class, int.class, Fiber.class, Object.class, Object.class),
            site, unit, module, symbol, arity);
        case 3 -> bindFallback("fallback03",
            MethodType.methodType(int.class, MutableCallSite.class, String.class, String.class,
                String.class, int.class, Fiber.class, Object.class, Object.class, Object.class),
            site, unit, module, symbol, arity);
        case 11 -> bindFallback("fallback11",
            MethodType.methodType(int.class, MutableCallSite.class, String.class, String.class,
                String.class, int.class, Fiber.class, long.class, Object.class),
            site, unit, module, symbol, arity);
        case 21 -> bindFallback("fallback21",
            MethodType.methodType(int.class, MutableCallSite.class, String.class, String.class,
                String.class, int.class, Fiber.class, long.class, long.class, Object.class),
            site, unit, module, symbol, arity);
        case 12 -> bindFallback("fallback12",
            MethodType.methodType(int.class, MutableCallSite.class, String.class, String.class,
                String.class, int.class, Fiber.class, long.class, Object.class, Object.class),
            site, unit, module, symbol, arity);
        default -> throw new LinkageError(
            "REFUSED: ImportBootstrap site has no scalar shape for " + lanes[0] + " words, "
                + lanes[1] + " refs");
      };
    } catch (ReflectiveOperationException e) {
      throw new LinkageError("REFUSED: cannot link ImportBootstrap fallback", e);
    }
  }

  /**
   * Bind one per-shape fallback's leading coordinates. The trailing
   * primitive {@code int arity} cannot be bound with {@link
   * MethodHandle#bindTo} (which needs a leading reference parameter), so it
   * is fixed with {@link MethodHandles#insertArguments} instead.
   */
  private static MethodHandle bindFallback(String method, MethodType type, MutableCallSite site,
      String unit, String module, String symbol, int arity)
      throws ReflectiveOperationException {
    MethodHandle h = MethodHandles.lookup().findStatic(ImportBootstrap.class, method, type);
    h = h.bindTo(site).bindTo(unit).bindTo(module).bindTo(symbol);
    return MethodHandles.insertArguments(h, 0, arity);
  }

  /**
   * Relink-or-invoke shared by every per-shape fallback: resolve the current
   * target (freezing the site at most once), then invoke it with the
   * call-site arguments. The {@code MethodHandle.invoke} call performs the
   * exact-shape invocation the frozen handle was built for.
   */
  private static int relinked(
      MutableCallSite site, String unit, String module, String symbol, int arity, Object[] args)
      throws Throwable {
    MethodHandle now = resolve(site, unit, module, symbol, arity);
    return (int) now.invokeWithArguments(args);
  }

  /**
   * Resolve the frozen-or-current target for a fallback call. When a
   * compatible {@code $direct} target (or a same-shape trampoline) is
   * available, freeze the site — once — and return it; otherwise return the
   * unfrozen trampoline-or-refusal without changing the site so a later
   * registration can still link.
   */
  private static MethodHandle resolve(
      MutableCallSite site, String unit, String module, String symbol, int arity) {
    MethodType type = site.type();
    int[] lanes = lanesOf(type);
    // Wave 33E-P2 fix: a deferred owner's wave materializes on first
    // touch; a settled universe (or an unknown owner) still refuses.
    Info target = lookupWithDemand(unit, module, symbol);
    if (target == null) {
      throw new IllegalStateException("REFUSED: ImportBootstrap " + unit + "." + module + "."
          + symbol + " is not registered (target module links after the caller, or never)");
    }
    if (target.kind != Abi.FUNCTION || target.wordArgs != lanes[0] || target.refArgs != lanes[1]) {
      throw new LinkageError("REFUSED: ImportBootstrap " + unit + "." + module + "." + symbol
          + " has no compatible $direct entry for call-site type " + type);
    }
    MethodHandle direct = target.directEntry();
    if (direct != null && direct.type().equals(type)) {
      freeze(site, direct);
      return direct;
    }
    MethodHandle trampoline = trampoline(target, lanes[0], lanes[1], type);
    if (trampoline == null) {
      throw new LinkageError("REFUSED: ImportBootstrap " + unit + "." + module + "." + symbol
          + " has no compatible $direct entry for call-site type " + type);
    }
    freeze(site, trampoline);
    return trampoline;
  }

  /** Transition a fallback site to its frozen target, at most once. */
  private static void freeze(MutableCallSite site, MethodHandle frozen) {
    if (FROZEN.add(site)) {
      site.setTarget(frozen);
    }
  }

  // ------------------------------------------------------- W23 $unboxed link

  /**
   * W23: bootstrap for an exact-typed cross-module case-of-call to a
   * multi-result callee. Same four static arguments {@code (unit, module,
   * symbol, arity)} and descriptor as {@link #bootstrap}; the call-site
   * type is {@code (Fiber, formals..) -> UnboxedRet$<Carrier>}. Link-time
   * binds the callee's {@code $unboxed} worker directly when the resolved
   * {@link Info} exposes a compatible entry (the site then runs with zero
   * {@code f.w}/{@code f.r} traffic, exactly like the same-module path);
   * otherwise the site stays mutable and every call retries the registry,
   * running the eager {@code invokeDirect*} trampoline plus bank read once
   * the target registers, or throwing until it does (same liveness rule
   * as the scalar bootstrap).
   */
  public static CallSite bootstrapUnboxed(
      MethodHandles.Lookup caller,
      String name,
      MethodType type,
      String unit,
      String module,
      String symbol,
      int arity) {
    if (type == null || unit == null || unit.isEmpty() || module == null || module.isEmpty()
        || symbol == null || symbol.isEmpty() || arity < 0) {
      throw new IllegalArgumentException("REFUSED: malformed ImportBootstrap $unboxed site");
    }
    checkSiteTypeUnboxed(type);
    int[] in = lanesOf(type);
    if (arity != in[0] + in[1]) {
      throw new LinkageError("REFUSED: ImportBootstrap $unboxed arity mismatch for " + unit + "."
          + module + "." + symbol + ": expected " + (in[0] + in[1]) + " but got " + arity);
    }
    int[] res = resLanesOf(type.returnType());
    if (res == null) {
      throw new LinkageError(
          "REFUSED: ImportBootstrap has no carrier for " + type.returnType());
    }
    Info target = lookup(unit, module, symbol);
    if (target != null && target.kind == Abi.FUNCTION
        && target.wordArgs == in[0] && target.refArgs == in[1]) {
      MethodHandle direct = target.unboxedEntry(type);
      if (direct != null && direct.type().equals(type)) {
        return new ConstantCallSite(direct);
      }
      // W35G: the target's $unboxed worker table is final once registered,
      // so a missing $unboxed entry freezes immediately to a bound
      // eager-trampoline handle (target + carrier constants): steady-state
      // calls skip lookup/unboxedEntry probes entirely, exactly like the
      // scalar bootstrap's eager ConstantCallSite trampoline below.
      MethodHandle eager = boundUnboxedTrampoline(target, in[0], in[1],
          (Class<?>) type.returnType(), type);
      if (eager != null) {
        return new ConstantCallSite(eager);
      }
    }
    // Registered after the caller links (or never): a MutableCallSite whose
    // per-shape fallback relinks on every call until a compatible $unboxed
    // entry appears (then it freezes), running the eager trampoline plus
    // exact-carrier build in the meantime (order-variant shapes stay exact).
    MutableCallSite site = new MutableCallSite(type);
    MethodHandle fallback = fallbackUnboxedHandle(site, in[0], in[1], type.returnType(), type,
        unit, module, symbol, arity);
    if (fallback == null) {
      throw new LinkageError("REFUSED: ImportBootstrap has no $unboxed shape for " + unit + "."
          + module + "." + symbol + " (" + in[0] + " words, " + in[1] + " refs)");
    }
    site.setTarget(fallback);
    return site;
  }

  /**
   * W23: validate an {@code $unboxed} call-site type: a leading {@code
   * Fiber}, {@code long} / {@code Object} lanes only (the lane gate), and
   * a specific {@code UnboxedRet} carrier return (the base class never
   * appears on a site).
   */
  private static void checkSiteTypeUnboxed(MethodType type) {
    if (type.parameterCount() < 1 || type.parameterType(0) != Fiber.class) {
      throw new IllegalArgumentException("REFUSED: ImportBootstrap $unboxed site must lead with Fiber");
    }
    lanesOf(type);
    Class<?> rt = type.returnType();
    if (rt == null || rt == UnboxedRet.class || !UnboxedRet.class.isAssignableFrom(rt)
        || resLanesOf(rt) == null) {
      throw new IllegalArgumentException(
          "REFUSED: ImportBootstrap $unboxed site needs an UnboxedRet carrier return");
    }
  }

  /**
   * W23: result-bank shape of one carrier class: {@code [wordBankLanes,
   * refLanes, doubleLanes]} where word-bank lanes include the doubles (both
   * ride the word bank; doubles convert on read). Mirrors the compiler's
   * carrier table exactly; unknown classes refuse fail-closed.
   */
  static int[] resLanesOf(Class<?> rt) {
    if (rt == null) {
      return null;
    }
    return switch (rt.getName()) {
      case "ghcjvm.rts.UnboxedRet$RetWW" -> new int[] {2, 0, 0};
      case "ghcjvm.rts.UnboxedRet$RetWWW" -> new int[] {3, 0, 0};
      case "ghcjvm.rts.UnboxedRet$RetWWWW" -> new int[] {4, 0, 0};
      case "ghcjvm.rts.UnboxedRet$RetWD" -> new int[] {2, 0, 1};
      case "ghcjvm.rts.UnboxedRet$RetDW" -> new int[] {2, 0, 1};
      case "ghcjvm.rts.UnboxedRet$RetDD" -> new int[] {2, 0, 2};
      case "ghcjvm.rts.UnboxedRet$RetWR" -> new int[] {1, 1, 0};
      case "ghcjvm.rts.UnboxedRet$RetRW" -> new int[] {1, 1, 0};
      case "ghcjvm.rts.UnboxedRet$RetW2R1" -> new int[] {2, 1, 0};
      case "ghcjvm.rts.UnboxedRet$RetRWW" -> new int[] {2, 1, 0};
      case "ghcjvm.rts.UnboxedRet$RetWRR" -> new int[] {1, 2, 0};
      case "ghcjvm.rts.UnboxedRet$RetRRW" -> new int[] {1, 2, 0};
      case "ghcjvm.rts.UnboxedRet$RetRR" -> new int[] {0, 2, 0};
      case "ghcjvm.rts.UnboxedRet$RetRRR" -> new int[] {0, 3, 0};
      case "ghcjvm.rts.UnboxedRet$RetRRRR" -> new int[] {0, 4, 0};
      // Track E: [wordBank, refs, doubles]; doubles ride the word bank.
      case "ghcjvm.rts.UnboxedRet$RetDR" -> new int[] {1, 1, 1};
      case "ghcjvm.rts.UnboxedRet$RetRD" -> new int[] {1, 1, 1};
      case "ghcjvm.rts.UnboxedRet$RetDDD" -> new int[] {3, 0, 3};
      case "ghcjvm.rts.UnboxedRet$RetWWD" -> new int[] {3, 0, 1};
      case "ghcjvm.rts.UnboxedRet$RetWDW" -> new int[] {3, 0, 1};
      case "ghcjvm.rts.UnboxedRet$RetDWW" -> new int[] {3, 0, 1};
      case "ghcjvm.rts.UnboxedRet$RetWDD" -> new int[] {3, 0, 2};
      case "ghcjvm.rts.UnboxedRet$RetDWD" -> new int[] {3, 0, 2};
      case "ghcjvm.rts.UnboxedRet$RetDDW" -> new int[] {3, 0, 2};
      case "ghcjvm.rts.UnboxedRet$RetDDDD" -> new int[] {4, 0, 4};
      case "ghcjvm.rts.UnboxedRet$RetDWWW" -> new int[] {4, 0, 1};
      case "ghcjvm.rts.UnboxedRet$RetWDWW" -> new int[] {4, 0, 1};
      case "ghcjvm.rts.UnboxedRet$RetWWDW" -> new int[] {4, 0, 1};
      case "ghcjvm.rts.UnboxedRet$RetWWWD" -> new int[] {4, 0, 1};
      case "ghcjvm.rts.UnboxedRet$RetDDWW" -> new int[] {4, 0, 2};
      case "ghcjvm.rts.UnboxedRet$RetDWDW" -> new int[] {4, 0, 2};
      case "ghcjvm.rts.UnboxedRet$RetDWWD" -> new int[] {4, 0, 2};
      case "ghcjvm.rts.UnboxedRet$RetWDDW" -> new int[] {4, 0, 2};
      case "ghcjvm.rts.UnboxedRet$RetWDWD" -> new int[] {4, 0, 2};
      case "ghcjvm.rts.UnboxedRet$RetWWDD" -> new int[] {4, 0, 2};
      case "ghcjvm.rts.UnboxedRet$RetDDDW" -> new int[] {4, 0, 3};
      case "ghcjvm.rts.UnboxedRet$RetDDWD" -> new int[] {4, 0, 3};
      case "ghcjvm.rts.UnboxedRet$RetDWDD" -> new int[] {4, 0, 3};
      case "ghcjvm.rts.UnboxedRet$RetWDDD" -> new int[] {4, 0, 3};
      default -> null;
    };
  }

  /**
   * W23: the per-shape fallback handle for an {@code $unboxed} site. The
   * input shape picks the fallback method (only the nine trampoline shapes
   * have one, mirroring the compiler gate); the result shape binds as
   * three ints and the four import coordinates bind like the scalar path.
   * The remaining live type is exactly the call-site type.
   */
  private static MethodHandle fallbackUnboxedHandle(MutableCallSite site, int words, int refs,
      Class<?> carrier, MethodType type, String unit, String module, String symbol, int arity) {
    String name = switch (words * 10 + refs) {
      case 0 -> "fallbackUnboxed00";
      case 10 -> "fallbackUnboxed10";
      case 20 -> "fallbackUnboxed20";
      case 30 -> "fallbackUnboxed30";
      case 1 -> "fallbackUnboxed01";
      case 2 -> "fallbackUnboxed02";
      case 3 -> "fallbackUnboxed03";
      case 11 -> "fallbackUnboxed11";
      case 21 -> "fallbackUnboxed21";
      case 12 -> "fallbackUnboxed12";
      default -> null;
    };
    if (name == null || carrier == null) {
      return null;
    }
    try {
      List<Class<?>> params = new ArrayList<>(
          List.of(MutableCallSite.class, String.class, String.class, String.class, int.class,
              Class.class));
      params.addAll(type.parameterList());
      MethodType mt = MethodType.methodType(UnboxedRet.class, params);
      // Bound like bindFallback (leading references via bindTo, the
      // trailing arity plus exact carrier class via insertArguments, which
      // bindTo cannot fix). The exact carrier keeps order-variant shapes
      // (WR vs RW, WD vs DW, WWR vs RWW, WRR vs RRW) exact.
      MethodHandle h = MethodHandles.lookup().findStatic(ImportBootstrap.class, name, mt);
      h = h.bindTo(site).bindTo(unit).bindTo(module).bindTo(symbol);
      return MethodHandles.insertArguments(h, 0, arity, carrier).asType(type);
    } catch (ReflectiveOperationException | RuntimeException | LinkageError e) {
      return null;
    }
  }

  // Per-shape fallbacks: one bound method per scalar lane shape so the
  // initial MutableCallSite target has exactly the call-site type. Each
  // collects its lanes and delegates to the shared relink-or-invoke above.

  private static int fallback00(
      MutableCallSite site, String unit, String module, String symbol, int arity, Fiber f)
      throws Throwable {
    return relinked(site, unit, module, symbol, arity, new Object[] {f});
  }

  private static int fallback10(
      MutableCallSite site, String unit, String module, String symbol, int arity, Fiber f, long w0)
      throws Throwable {
    return relinked(site, unit, module, symbol, arity, new Object[] {f, w0});
  }

  private static int fallback20(MutableCallSite site, String unit, String module, String symbol,
      int arity, Fiber f, long w0, long w1) throws Throwable {
    return relinked(site, unit, module, symbol, arity, new Object[] {f, w0, w1});
  }

  private static int fallback30(MutableCallSite site, String unit, String module, String symbol,
      int arity, Fiber f, long w0, long w1, long w2) throws Throwable {
    return relinked(site, unit, module, symbol, arity, new Object[] {f, w0, w1, w2});
  }

  private static int fallback01(
      MutableCallSite site, String unit, String module, String symbol, int arity, Fiber f, Object r0)
      throws Throwable {
    return relinked(site, unit, module, symbol, arity, new Object[] {f, r0});
  }

  private static int fallback02(MutableCallSite site, String unit, String module, String symbol,
      int arity, Fiber f, Object r0, Object r1) throws Throwable {
    return relinked(site, unit, module, symbol, arity, new Object[] {f, r0, r1});
  }

  private static int fallback03(MutableCallSite site, String unit, String module, String symbol,
      int arity, Fiber f, Object r0, Object r1, Object r2) throws Throwable {
    return relinked(site, unit, module, symbol, arity, new Object[] {f, r0, r1, r2});
  }

  private static int fallback11(MutableCallSite site, String unit, String module, String symbol,
      int arity, Fiber f, long w0, Object r0) throws Throwable {
    return relinked(site, unit, module, symbol, arity, new Object[] {f, w0, r0});
  }

  private static int fallback21(MutableCallSite site, String unit, String module, String symbol,
      int arity, Fiber f, long w0, long w1, Object r0) throws Throwable {
    return relinked(site, unit, module, symbol, arity, new Object[] {f, w0, w1, r0});
  }

  private static int fallback12(MutableCallSite site, String unit, String module, String symbol,
      int arity, Fiber f, long w0, Object r0, Object r1) throws Throwable {
    return relinked(site, unit, module, symbol, arity, new Object[] {f, w0, r0, r1});
  }

  // --------------------------------------------- W23 $unboxed fallbacks

  /**
   * W23: one {@code $unboxed} fallback call: resolve the target, freeze to
   * a bound worker handle when the site type matches exactly, else run the
   * eager {@code invokeDirect*} trampoline plus bank read. A non-{@code
   * RETURN} status carries no lanes, so the fallback returns null and the
   * caller runs its eager path (which reproduces the exact legacy status
   * handling). Until the target registers, every call throws, same as the
   * scalar path.
   */
  private static MethodHandle resolveUnboxedDirect(MutableCallSite site, Info target,
      String unit, String module, String symbol, int words, int refs) {
    if (target == null) {
      // Wave 33E-P2 fix: same demand wave as the scalar path (the
      // per-shape fallback callers below re-fetch with the same helper,
      // so their trailing trampoline invoke sees the same target).
      target = lookupWithDemand(unit, module, symbol);
    }
    if (target == null) {
      throw new IllegalStateException("REFUSED: ImportBootstrap $unboxed " + unit + "." + module
          + "." + symbol + " is not registered (target module links after the caller, or never)");
    }
    if (target.kind != Abi.FUNCTION || target.wordArgs != words || target.refArgs != refs) {
      throw new LinkageError("REFUSED: ImportBootstrap $unboxed " + unit + "." + module + "."
          + symbol + " has no compatible entry for call-site type " + site.type());
    }
    MethodHandle direct = target.unboxedEntry(site.type());
    if (direct != null && direct.type().equals(site.type())) {
      freeze(site, direct);
      return direct;
    }
    // W35G: lazy-registration path mirrors the eager bootstrap above: freeze
    // the site to the bound eager trampoline so later calls skip the
    // registry/unboxedEntry probes (scalar resolve freezes the same way).
    MethodHandle eager = boundUnboxedTrampoline(target, words, refs,
        (Class<?>) site.type().returnType(), site.type());
    if (eager != null) {
      freeze(site, eager);
      return eager;
    }
    return null;
  }

  /**
   * W35G: bound eager-trampoline handle for one {@code $unboxed} shape when
   * the target exposes no matching {@code $unboxed} worker. Binds {@code
   * (carrier, target)} as constants into the matching static {@code
   * eagerUnboxedNN} helper (which runs the {@code invokeDirect*} fast entry
   * plus the exact-carrier build), so the frozen site carries zero {@code
   * Info} indirection on the steady-state path. Returns null outside the
   * lane table (callers keep the legacy mutable fallback, preserving every
   * refusal check).
   */
  private static MethodHandle boundUnboxedTrampoline(
      Info target, int words, int refs, Class<?> carrier, MethodType type) {
    String name = switch (words * 10 + refs) {
      case 0 -> "eagerUnboxed00";
      case 10 -> "eagerUnboxed10";
      case 20 -> "eagerUnboxed20";
      case 30 -> "eagerUnboxed30";
      case 1 -> "eagerUnboxed01";
      case 2 -> "eagerUnboxed02";
      case 3 -> "eagerUnboxed03";
      case 11 -> "eagerUnboxed11";
      case 21 -> "eagerUnboxed21";
      case 12 -> "eagerUnboxed12";
      default -> null;
    };
    if (name == null || carrier == null) {
      return null;
    }
    try {
      List<Class<?>> params = new ArrayList<>(
          List.of(Class.class, Info.class, Fiber.class));
      params.addAll(type.parameterList().subList(1, type.parameterList().size()));
      MethodType mt = MethodType.methodType(UnboxedRet.class, params);
      MethodHandle h = MethodHandles.lookup().findStatic(ImportBootstrap.class, name, mt);
      h = h.bindTo(carrier).bindTo(target);
      return h.asType(type);
    } catch (ReflectiveOperationException | RuntimeException | LinkageError e) {
      return null;
    }
  }

  private static UnboxedRet eagerUnboxed00(Class<?> carrier, Info target, Fiber f) {
    int depth0 = f.stackDepthRefs();
    Info top0 = f.topInfo();
    return finishUnboxedFallback(carrier, f, depth0, top0, target.invokeDirect0(f));
  }

  private static UnboxedRet eagerUnboxed10(Class<?> carrier, Info target, Fiber f, long w0) {
    int depth0 = f.stackDepthRefs();
    Info top0 = f.topInfo();
    return finishUnboxedFallback(carrier, f, depth0, top0, target.invokeDirectW1(f, w0));
  }

  private static UnboxedRet eagerUnboxed20(
      Class<?> carrier, Info target, Fiber f, long w0, long w1) {
    int depth0 = f.stackDepthRefs();
    Info top0 = f.topInfo();
    return finishUnboxedFallback(carrier, f, depth0, top0, target.invokeDirectW2(f, w0, w1));
  }

  private static UnboxedRet eagerUnboxed30(
      Class<?> carrier, Info target, Fiber f, long w0, long w1, long w2) {
    int depth0 = f.stackDepthRefs();
    Info top0 = f.topInfo();
    return finishUnboxedFallback(carrier, f, depth0, top0, target.invokeDirectW3(f, w0, w1, w2));
  }

  private static UnboxedRet eagerUnboxed01(Class<?> carrier, Info target, Fiber f, Object r0) {
    int depth0 = f.stackDepthRefs();
    Info top0 = f.topInfo();
    return finishUnboxedFallback(carrier, f, depth0, top0, target.invokeDirectR1(f, r0));
  }

  private static UnboxedRet eagerUnboxed02(
      Class<?> carrier, Info target, Fiber f, Object r0, Object r1) {
    int depth0 = f.stackDepthRefs();
    Info top0 = f.topInfo();
    return finishUnboxedFallback(carrier, f, depth0, top0, target.invokeDirectR2(f, r0, r1));
  }

  private static UnboxedRet eagerUnboxed03(
      Class<?> carrier, Info target, Fiber f, Object r0, Object r1, Object r2) {
    int depth0 = f.stackDepthRefs();
    Info top0 = f.topInfo();
    return finishUnboxedFallback(carrier, f, depth0, top0, target.invokeDirectR3(f, r0, r1, r2));
  }

  private static UnboxedRet eagerUnboxed11(
      Class<?> carrier, Info target, Fiber f, long w0, Object r0) {
    int depth0 = f.stackDepthRefs();
    Info top0 = f.topInfo();
    return finishUnboxedFallback(carrier, f, depth0, top0, target.invokeDirectW1R1(f, w0, r0));
  }

  private static UnboxedRet eagerUnboxed21(
      Class<?> carrier, Info target, Fiber f, long w0, long w1, Object r0) {
    int depth0 = f.stackDepthRefs();
    Info top0 = f.topInfo();
    return finishUnboxedFallback(carrier, f, depth0, top0, target.invokeDirectW2R1(f, w0, w1, r0));
  }

  private static UnboxedRet eagerUnboxed12(
      Class<?> carrier, Info target, Fiber f, long w0, Object r0, Object r1) {
    int depth0 = f.stackDepthRefs();
    Info top0 = f.topInfo();
    return finishUnboxedFallback(carrier, f, depth0, top0, target.invokeDirectW1R2(f, w0, r0, r1));
  }

  private static UnboxedRet finishUnboxedFallback(
      Class<?> carrier, Fiber f, int depth0, Info top0, int st) {
    if (st != Abi.RETURN || f.stackDepthRefs() != depth0 || f.topInfo() != top0) {
      // W23/W30D: encode real Abi statuses as (st + 1) so Abi.CONTINUE (0)
      // never collides with the 0 sentinel left by a pure $unboxed worker
      // bounce (whose caller must pop its own pushed return frame and retry).
      f.unboxedStatus = st + 1;
      return null;
    }
    return UnboxedRet.fromCarrier(carrier, f);
  }

  private static UnboxedRet fallbackUnboxed00(MutableCallSite site, String unit, String module,
      String symbol, int arity, Class<?> carrier, Fiber f) throws Throwable {
    Info target = lookupWithDemand(unit, module, symbol);
    MethodHandle direct = resolveUnboxedDirect(site, target, unit, module, symbol, 0, 0);
    if (direct != null) {
      return (UnboxedRet) direct.invoke(f);
    }
    int depth0 = f.stackDepthRefs();
    Info top0 = f.topInfo();
    return finishUnboxedFallback(carrier, f, depth0, top0, target.invokeDirect0(f));
  }

  private static UnboxedRet fallbackUnboxed10(MutableCallSite site, String unit, String module,
      String symbol, int arity, Class<?> carrier, Fiber f, long w0) throws Throwable {
    Info target = lookupWithDemand(unit, module, symbol);
    MethodHandle direct = resolveUnboxedDirect(site, target, unit, module, symbol, 1, 0);
    if (direct != null) {
      return (UnboxedRet) direct.invoke(f, w0);
    }
    int depth0 = f.stackDepthRefs();
    Info top0 = f.topInfo();
    return finishUnboxedFallback(carrier, f, depth0, top0, target.invokeDirectW1(f, w0));
  }

  private static UnboxedRet fallbackUnboxed20(MutableCallSite site, String unit, String module,
      String symbol, int arity, Class<?> carrier, Fiber f, long w0, long w1)
      throws Throwable {
    Info target = lookupWithDemand(unit, module, symbol);
    MethodHandle direct = resolveUnboxedDirect(site, target, unit, module, symbol, 2, 0);
    if (direct != null) {
      return (UnboxedRet) direct.invoke(f, w0, w1);
    }
    int depth0 = f.stackDepthRefs();
    Info top0 = f.topInfo();
    return finishUnboxedFallback(carrier, f, depth0, top0, target.invokeDirectW2(f, w0, w1));
  }

  private static UnboxedRet fallbackUnboxed30(MutableCallSite site, String unit, String module,
      String symbol, int arity, Class<?> carrier, Fiber f, long w0, long w1, long w2)
      throws Throwable {
    Info target = lookupWithDemand(unit, module, symbol);
    MethodHandle direct = resolveUnboxedDirect(site, target, unit, module, symbol, 3, 0);
    if (direct != null) {
      return (UnboxedRet) direct.invoke(f, w0, w1, w2);
    }
    int depth0 = f.stackDepthRefs();
    Info top0 = f.topInfo();
    return finishUnboxedFallback(carrier, f, depth0, top0, target.invokeDirectW3(f, w0, w1, w2));
  }

  private static UnboxedRet fallbackUnboxed01(MutableCallSite site, String unit, String module,
      String symbol, int arity, Class<?> carrier, Fiber f, Object r0) throws Throwable {
    Info target = lookupWithDemand(unit, module, symbol);
    MethodHandle direct = resolveUnboxedDirect(site, target, unit, module, symbol, 0, 1);
    if (direct != null) {
      return (UnboxedRet) direct.invoke(f, r0);
    }
    int depth0 = f.stackDepthRefs();
    Info top0 = f.topInfo();
    return finishUnboxedFallback(carrier, f, depth0, top0, target.invokeDirectR1(f, r0));
  }

  private static UnboxedRet fallbackUnboxed02(MutableCallSite site, String unit, String module,
      String symbol, int arity, Class<?> carrier, Fiber f, Object r0, Object r1)
      throws Throwable {
    Info target = lookupWithDemand(unit, module, symbol);
    MethodHandle direct = resolveUnboxedDirect(site, target, unit, module, symbol, 0, 2);
    if (direct != null) {
      return (UnboxedRet) direct.invoke(f, r0, r1);
    }
    int depth0 = f.stackDepthRefs();
    Info top0 = f.topInfo();
    return finishUnboxedFallback(carrier, f, depth0, top0, target.invokeDirectR2(f, r0, r1));
  }

  private static UnboxedRet fallbackUnboxed03(MutableCallSite site, String unit, String module,
      String symbol, int arity, Class<?> carrier, Fiber f, Object r0, Object r1, Object r2)
      throws Throwable {
    Info target = lookupWithDemand(unit, module, symbol);
    MethodHandle direct = resolveUnboxedDirect(site, target, unit, module, symbol, 0, 3);
    if (direct != null) {
      return (UnboxedRet) direct.invoke(f, r0, r1, r2);
    }
    int depth0 = f.stackDepthRefs();
    Info top0 = f.topInfo();
    return finishUnboxedFallback(carrier, f, depth0, top0, target.invokeDirectR3(f, r0, r1, r2));
  }

  private static UnboxedRet fallbackUnboxed11(MutableCallSite site, String unit, String module,
      String symbol, int arity, Class<?> carrier, Fiber f, long w0, Object r0)
      throws Throwable {
    Info target = lookupWithDemand(unit, module, symbol);
    MethodHandle direct = resolveUnboxedDirect(site, target, unit, module, symbol, 1, 1);
    if (direct != null) {
      return (UnboxedRet) direct.invoke(f, w0, r0);
    }
    int depth0 = f.stackDepthRefs();
    Info top0 = f.topInfo();
    return finishUnboxedFallback(carrier, f, depth0, top0, target.invokeDirectW1R1(f, w0, r0));
  }

  private static UnboxedRet fallbackUnboxed21(MutableCallSite site, String unit, String module,
      String symbol, int arity, Class<?> carrier, Fiber f, long w0, long w1, Object r0)
      throws Throwable {
    Info target = lookupWithDemand(unit, module, symbol);
    MethodHandle direct = resolveUnboxedDirect(site, target, unit, module, symbol, 2, 1);
    if (direct != null) {
      return (UnboxedRet) direct.invoke(f, w0, w1, r0);
    }
    int depth0 = f.stackDepthRefs();
    Info top0 = f.topInfo();
    return finishUnboxedFallback(carrier, f, depth0, top0, target.invokeDirectW2R1(f, w0, w1, r0));
  }

  private static UnboxedRet fallbackUnboxed12(MutableCallSite site, String unit, String module,
      String symbol, int arity, Class<?> carrier, Fiber f, long w0, Object r0,
      Object r1) throws Throwable {
    Info target = lookupWithDemand(unit, module, symbol);
    MethodHandle direct = resolveUnboxedDirect(site, target, unit, module, symbol, 1, 2);
    if (direct != null) {
      return (UnboxedRet) direct.invoke(f, w0, r0, r1);
    }
    int depth0 = f.stackDepthRefs();
    Info top0 = f.topInfo();
    return finishUnboxedFallback(carrier, f, depth0, top0, target.invokeDirectW1R2(f, w0, r0, r1));
  }
}
