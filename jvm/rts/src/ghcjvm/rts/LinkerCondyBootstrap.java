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

  /** Link-published settled immutable descriptors, keyed by canonical static symbol. */
  private static final ConcurrentHashMap<String, Info> INFOS = new ConcurrentHashMap<>();

  private LinkerCondyBootstrap() {}

  /** Whether the compiler may emit {@code LinkerCondyBootstrap} condy entries. */
  public static boolean isEnabled() {
    return Boolean.getBoolean("ghcjvm.codegen.linkerCondy");
  }

  /**
   * Publish a settled immutable value under its canonical symbol. First link
   * wins; a conflicting second publication refuses instead of silently
   * aliasing (mirrors {@link CafRegistry} commit-conflict refusal).
   */
  public static void publish(String symbol, Object value) {
    if (symbol == null || value == null) {
      throw new IllegalArgumentException("linker-condy symbol and value");
    }
    Object prev = VALUES.putIfAbsent(symbol, value);
    if (prev != null && prev != value) {
      throw new IllegalStateException("linker-condy value conflict on " + symbol);
    }
  }

  /** Publish a settled immutable descriptor under its canonical symbol. */
  public static void publishInfo(String symbol, Info info) {
    if (symbol == null || info == null) {
      throw new IllegalArgumentException("linker-condy symbol and info");
    }
    Info prev = INFOS.putIfAbsent(symbol, info);
    if (prev != null && prev != info) {
      throw new IllegalStateException("linker-condy info conflict on " + symbol);
    }
  }

  /**
   * Resolve one manifest condy. Consults only the link-published immutable
   * tables ({@link #VALUES}, {@link #INFOS}); never the CAF registry, so a
   * mutable CAF symbol has no entry and refuses fail-closed instead of
   * caching a sticky failure (INV-RTS-003).
   */
  public static Object bootstrap(
      MethodHandles.Lookup lookup,
      String name,
      Class<?> type,
      String unit,
      String module,
      String symbol)
      throws BootstrapMethodError {
    if (!ALLOWED_TYPES.contains(type)) {
      throw new BootstrapMethodError(
          "LinkerCondyBootstrap condy type must be one of " + ALLOWED_TYPES + ", got " + type);
    }
    if (unit == null || module == null || symbol == null) {
      throw new BootstrapMethodError("LinkerCondyBootstrap requires (unit, module, symbol)");
    }
    Object value = VALUES.get(symbol);
    if (value != null && type.isInstance(value)) {
      return value;
    }
    Info info = INFOS.get(symbol);
    if (info != null && type.isInstance(info)) {
      return info;
    }
    if (value != null || info != null) {
      throw new BootstrapMethodError(
          "LinkerCondyBootstrap: settled immutable for "
              + unit
              + "."
              + module
              + "."
              + symbol
              + " is not a "
              + type.getName());
    }
    throw new BootstrapMethodError(
        "LinkerCondyBootstrap: no settled immutable for "
            + unit
            + "."
            + module
            + "."
            + symbol);
  }

  /** Test seam: clear the link-published tables (test isolation). */
  public static void resetForTest() {
    VALUES.clear();
    INFOS.clear();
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
