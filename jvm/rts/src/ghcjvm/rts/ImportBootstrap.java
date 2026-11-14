// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.CallSite;
import java.lang.invoke.ConstantCallSite;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.lang.invoke.MutableCallSite;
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
  public static final Set<String> ALLOWED_BOOTSTRAPS = Set.of("bootstrap");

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
    Info target = lookup(unit, module, symbol);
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
}
