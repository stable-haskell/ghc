// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.CallSite;
import java.lang.invoke.ConstantCallSite;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.util.Set;

/**
 * Content-addressed {@code CONSTANT_Dynamic} / {@code invokedynamic} bootstrap
 * for per-SCC hidden classes (Slice 2, ADR 0031, amending ADR 0012 §1a).
 *
 * <p>Each candidate SCC class carries one {@code CONSTANT_Dynamic} entry per
 * cross-SCC edge, whose only static argument is an integer {@code depSlot},
 * plus optional {@code invokedynamic} sites for cross-SCC {@code $direct}
 * calls with the same integer slot. Resolution goes exclusively through the
 * hidden class's verified {@code classData} ({@link CasClassData}, supplied by
 * {@link CasHiddenLoader} after {@link Loader#check} verified the bytes):
 *
 * <ul>
 *   <li>{@code condyInfo}: resolves the cross-SCC {@link Info} at
 *       {@code depSlot}. The requested {@code type} must be {@code Info} (or
 *       {@code Object}); anything else refuses fail-closed.</li>
 *   <li>{@code condyClosure}: resolves the cross-SCC settled value
 *       ({@link Con} singleton / manifest static) at {@code depSlot}. The
 *       requested {@code type} must accept the value.</li>
 *   <li>{@code indyDirect}: links the cross-SCC {@code $direct} handle at
 *       {@code depSlot} as a {@link ConstantCallSite} when its type equals
 *       the call-site type exactly; otherwise refuses fail-closed with no
 *       fallback mutation.</li>
 * </ul>
 *
 * <p>No guest-supplied {@code MethodHandle}, {@code MethodType},
 * {@code Class}, or nested {@code Dynamic} constant ever reaches these
 * bootstraps ({@link Loader} refuses such static arguments): the integer slot
 * indexes RTS-verified tables only. HotSpot C2 / Graal treat the resolved
 * {@code CONSTANT_Dynamic} + {@code ConstantCallSite} constants as
 * compile-time constants and inline straight across SCC boundaries.
 *
 * <p>Only the {@link Loader}-validated shapes below are reachable from guest
 * code: owner {@code ghcjvm.rts.CasLinkBootstrap}, an allowlisted name, and
 * one of the two exact descriptors {@link #CONDY_DESC} / {@link #INDY_DESC}.
 */
public final class CasLinkBootstrap {
  /** Bootstrap method names the loader allowlists (ADR 0031). */
  public static final Set<String> ALLOWED_BOOTSTRAPS =
      Set.of("condyInfo", "condyClosure", "indyDirect");

  /**
   * The exact condy bootstrap descriptor, mirrored by the compiler
   * ({@code CasCondyEmitter}) and allowlisted in {@link Loader}:
   * {@code (Lookup, String, Class, int) Object}. The trailing int is the
   * linkage-table slot, passed as a single {@code CONSTANT_Integer} static
   * argument.
   */
  public static final String CONDY_DESC =
      "(Ljava/lang/invoke/MethodHandles$Lookup;Ljava/lang/String;Ljava/lang/Class;I)Ljava/lang/Object;";

  /**
   * The exact indy bootstrap descriptor, mirrored by the compiler and
   * allowlisted in {@link Loader}:
   * {@code (Lookup, String, MethodType, int) CallSite}.
   */
  public static final String INDY_DESC =
      "(Ljava/lang/invoke/MethodHandles$Lookup;Ljava/lang/String;Ljava/lang/invoke/MethodType;I)Ljava/lang/invoke/CallSite;";

  private CasLinkBootstrap() {}

  /**
   * Resolve one cross-SCC {@link Info} from verified hidden-class classData.
   *
   * @param lookup the guest lookup (never used for class access; only for
   *     {@code classData} linkage identity)
   * @param name the dynamic-constant name (observational only)
   * @param type the requested value type ({@code Info} or {@code Object})
   * @param depSlot linkage-table slot (non-negative; refused otherwise)
   */
  /*
   * Note [B3 CasLink Cold Outlining]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The three bootstrap entries are cross-SCC hot paths (HotSpot folds the
   * resolved constants inline): every refusal string builds out of line in
   * the cold `refuse*` helpers, so `condyInfo` / `condyClosure` /
   * `indyDirect` / `checkSiteType` / `classData` carry zero string
   * concatenation and stay under the C2 325B inline budget. Refusal classes
   * and messages are byte-identical; resolution semantics are untouched.
   */

  public static Object condyInfo(
      MethodHandles.Lookup lookup, String name, Class<?> type, int depSlot) {
    CasClassData data = classData(lookup);
    if (depSlot < 0) {
      throw refuseNegativeSlot("condyInfo", depSlot);
    }
    if (type == null || !(type == Info.class || type == Object.class)) {
      throw refuseInfoType(type);
    }
    Info info = data.info(depSlot);
    if (info == null) {
      throw refuseMissingInfo(depSlot);
    }
    return info;
  }

  /**
   * Resolve one cross-SCC settled value ({@link Con} singleton or manifest
   * static) from verified hidden-class classData. Mutable CAFs never resolve
   * here ({@code INV-RTS-003}): they have no entry and refuse fail-closed.
   */
  public static Object condyClosure(
      MethodHandles.Lookup lookup, String name, Class<?> type, int depSlot) {
    CasClassData data = classData(lookup);
    if (depSlot < 0) {
      throw refuseNegativeSlot("condyClosure", depSlot);
    }
    if (type == null) {
      throw refuseNullClosureType();
    }
    Object value = data.value(depSlot);
    if (value == null) {
      throw refuseMissingValue(depSlot);
    }
    // Object accepts every settled value; skip the isInstance walk there.
    if (type != Object.class && !type.isInstance(value)) {
      throw refuseValueType(depSlot, type);
    }
    return value;
  }

  /**
   * Link one cross-SCC {@code $direct} call site. The call-site type is the
   * scalar lane signature ({@code (Fiber, words.., refs..) int}); the
   * resolved handle must equal it exactly, else the link refuses fail-closed.
   * No fallback mutation: the site is a {@link ConstantCallSite} so C2 folds
   * it as a compile-time constant.
   */
  public static CallSite indyDirect(
      MethodHandles.Lookup lookup, String name, MethodType type, int depSlot) {
    CasClassData data = classData(lookup);
    if (depSlot < 0) {
      throw refuseNegativeSlot("indyDirect", depSlot);
    }
    checkSiteType(type);
    MethodHandle direct = data.direct(depSlot);
    if (direct == null) {
      throw refuseMissingDirect(depSlot);
    }
    MethodType handleType = direct.type();
    if (!handleType.equals(type)) {
      throw refuseDirectType(handleType, type);
    }
    return new ConstantCallSite(direct);
  }

  /** Read the verified linkage table; never trusts guest class access. */
  private static CasClassData classData(MethodHandles.Lookup lookup) {
    if (lookup == null) {
      throw refuseNullLookup();
    }
    try {
      return MethodHandles.classData(lookup, "_", CasClassData.class);
    } catch (IllegalAccessException e) {
      throw refuseBadClassData(e);
    }
  }

  /** Validate the call-site shape: {@code (Fiber, longs.., Objects..) int}. */
  private static void checkSiteType(MethodType type) {
    if (type == null || type.returnType() != int.class) {
      throw refuseSiteReturn(type);
    }
    int count = type.parameterCount();
    if (count < 1 || type.parameterType(0) != Fiber.class) {
      throw refuseSiteLead(type);
    }
    checkSiteLanes(type, count);
  }

  /** Cold lane-shape scan (See Note [B3 CasLink Cold Outlining]). */
  private static void checkSiteLanes(MethodType type, int count) {
    for (int i = 1; i < count; i++) {
      Class<?> p = type.parameterType(i);
      if (p != long.class && p != Object.class) {
        throw refuseSiteLane(p);
      }
    }
  }

  /** Cold refusal builder (See Note [B3 CasLink Cold Outlining]). */
  private static BootstrapMethodError refuseNegativeSlot(String entry, int depSlot) {
    return new BootstrapMethodError("CasLinkBootstrap " + entry + ": negative depSlot " + depSlot);
  }

  /** Cold refusal builder (See Note [B3 CasLink Cold Outlining]). */
  private static BootstrapMethodError refuseInfoType(Class<?> type) {
    return new BootstrapMethodError(
        "CasLinkBootstrap condyInfo: type must be Info or Object, got " + type);
  }

  /** Cold refusal builder (See Note [B3 CasLink Cold Outlining]). */
  private static BootstrapMethodError refuseMissingInfo(int depSlot) {
    return new BootstrapMethodError(
        "CasLinkBootstrap condyInfo: no Info at depSlot " + depSlot);
  }

  /** Cold refusal builder (See Note [B3 CasLink Cold Outlining]). */
  private static BootstrapMethodError refuseNullClosureType() {
    return new BootstrapMethodError("CasLinkBootstrap condyClosure: null type");
  }

  /** Cold refusal builder (See Note [B3 CasLink Cold Outlining]). */
  private static BootstrapMethodError refuseMissingValue(int depSlot) {
    return new BootstrapMethodError(
        "CasLinkBootstrap condyClosure: no settled value at depSlot " + depSlot);
  }

  /** Cold refusal builder (See Note [B3 CasLink Cold Outlining]). */
  private static BootstrapMethodError refuseValueType(int depSlot, Class<?> type) {
    return new BootstrapMethodError("CasLinkBootstrap condyClosure: settled value at depSlot "
        + depSlot + " is not a " + type.getName());
  }

  /** Cold refusal builder (See Note [B3 CasLink Cold Outlining]). */
  private static BootstrapMethodError refuseMissingDirect(int depSlot) {
    return new BootstrapMethodError(
        "CasLinkBootstrap indyDirect: no $direct handle at depSlot " + depSlot);
  }

  /** Cold refusal builder (See Note [B3 CasLink Cold Outlining]). */
  private static BootstrapMethodError refuseDirectType(MethodType handle, MethodType site) {
    return new BootstrapMethodError("CasLinkBootstrap indyDirect: handle type " + handle
        + " mismatches call-site type " + site);
  }

  /** Cold refusal builder (See Note [B3 CasLink Cold Outlining]). */
  private static BootstrapMethodError refuseNullLookup() {
    return new BootstrapMethodError("CasLinkBootstrap: null caller lookup");
  }

  /** Cold refusal builder (See Note [B3 CasLink Cold Outlining]). */
  private static BootstrapMethodError refuseBadClassData(IllegalAccessException e) {
    return new BootstrapMethodError("CasLinkBootstrap: classData is not a CasClassData", e);
  }

  /** Cold refusal builder (See Note [B3 CasLink Cold Outlining]). */
  private static BootstrapMethodError refuseSiteReturn(MethodType type) {
    return new BootstrapMethodError(
        "CasLinkBootstrap indyDirect: site must return int, got " + type);
  }

  /** Cold refusal builder (See Note [B3 CasLink Cold Outlining]). */
  private static BootstrapMethodError refuseSiteLead(MethodType type) {
    return new BootstrapMethodError(
        "CasLinkBootstrap indyDirect: site must lead with Fiber, got " + type);
  }

  /** Cold refusal builder (See Note [B3 CasLink Cold Outlining]). */
  private static BootstrapMethodError refuseSiteLane(Class<?> p) {
    return new BootstrapMethodError(
        "CasLinkBootstrap indyDirect: site takes only long/Object lanes, not " + p);
  }

  /** Test seam: resolve an {@code Info} directly from an explicit table. */
  static Object condyInfoForTest(CasClassData data, Class<?> type, int depSlot) {
    if (data == null) {
      throw new BootstrapMethodError("CasLinkBootstrap condyInfo: null CasClassData table");
    }
    if (depSlot < 0) {
      throw refuseNegativeSlot("condyInfo", depSlot);
    }
    if (type != Info.class && type != Object.class) {
      throw refuseInfoType(type);
    }
    Info info = data.info(depSlot);
    if (info == null) {
      throw new BootstrapMethodError("REFUSED: no Info at depSlot " + depSlot);
    }
    return info;
  }
}
