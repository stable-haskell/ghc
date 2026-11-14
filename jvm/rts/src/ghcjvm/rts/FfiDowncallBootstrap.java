// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.CallSite;
import java.lang.invoke.ConstantCallSite;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.util.Set;

/**
 * Bootstrap for FFM downcall {@code invokedynamic} sites (ADR 0012 §1a, W16-1).
 *
 * <p>Each bootstrap resolves {@code (symbol, sig)} through {@link
 * MallocOps#resolveDowncallPlan} once at link time and returns a {@link
 * ConstantCallSite}:
 *
 * <ul>
 *   <li>When the plan is a statically binary-verified errno-free leaf
 *       ({@link MallocOps#planIsVerifiedLeaf}) and the call-site type
 *       matches the plan's unboxed {@code (long x arity) -> long} handle
 *       exactly, the site binds directly to that handle: the downcall
 *       inlines straight through the {@code ConstantCallSite} with no
 *       carrier lookup, no errno segment, and no {@code checkPostCall}.</li>
 *   <li>Otherwise (unverified symbol, non-leaf, mismatched type) the site
 *       binds a bound adapter to {@link MallocOps#invokeForeignPlan} with
 *       {@code (plan, symbol, sig)} fixed and the call-site parameters
 *       collected, so every call keeps the exact boxed-plan errno and
 *       borrow semantics.</li>
 * </ul>
 *
 * <p>Only the {@code Loader}-validated shapes below are reachable from
 * guest code: the bootstrap owner, names, the exact descriptor, and the
 * single {@code CONSTANT_String} signature argument are all allowlisted in
 * {@link Loader} (ADR 0012 §1a). No guest-supplied {@code MethodHandle},
 * {@code MethodType}, {@code Class}, or {@code Dynamic} constant can reach
 * a bootstrap.
 */
public final class FfiDowncallBootstrap {
  /** Bootstrap method names the loader allowlists (ADR 0012 §1a, W16-1). */
  public static final Set<String> ALLOWED_BOOTSTRAPS = Set.of(
      "bootstrapPlan0",
      "bootstrapPlan1",
      "bootstrapPlan2",
      "bootstrapPlan3",
      "bootstrapPlan4",
      "bootstrapPlan5",
      "bootstrapPlan6");

  private FfiDowncallBootstrap() {}

  public static CallSite bootstrapPlan0(
      MethodHandles.Lookup lookup, String symbol, MethodType type, String sig) {
    return planSite(symbol, type, sig, 0);
  }

  public static CallSite bootstrapPlan1(
      MethodHandles.Lookup lookup, String symbol, MethodType type, String sig) {
    return planSite(symbol, type, sig, 1);
  }

  public static CallSite bootstrapPlan2(
      MethodHandles.Lookup lookup, String symbol, MethodType type, String sig) {
    return planSite(symbol, type, sig, 2);
  }

  public static CallSite bootstrapPlan3(
      MethodHandles.Lookup lookup, String symbol, MethodType type, String sig) {
    return planSite(symbol, type, sig, 3);
  }

  public static CallSite bootstrapPlan4(
      MethodHandles.Lookup lookup, String symbol, MethodType type, String sig) {
    return planSite(symbol, type, sig, 4);
  }

  public static CallSite bootstrapPlan5(
      MethodHandles.Lookup lookup, String symbol, MethodType type, String sig) {
    return planSite(symbol, type, sig, 5);
  }

  public static CallSite bootstrapPlan6(
      MethodHandles.Lookup lookup, String symbol, MethodType type, String sig) {
    return planSite(symbol, type, sig, 6);
  }

  /**
   * Link one FFI downcall site. A verified leaf whose unboxed handle
   * matches {@code type} exactly binds directly; everything else binds the
   * boxed-plan adapter (identical errno/borrow semantics, resolved through
   * the same cached plan the per-call path would use).
   */
  private static CallSite planSite(String symbol, MethodType type, String sig, int arity) {
    if (symbol == null || symbol.isEmpty() || type == null || sig == null) {
      throw new IllegalArgumentException("REFUSED: malformed FFI downcall site");
    }
    Object plan = null;
    try {
      plan = MallocOps.resolveDowncallPlan(symbol, sig);
    } catch (RuntimeException ignored) {
      // Unresolvable here still links: the adapter falls back to
      // invokeForeign with identical loud refusal at call time.
    }
    if (plan != null && MallocOps.planIsVerifiedLeaf(plan)) {
      MethodHandle direct = MallocOps.planLeafHandle(plan, arity);
      if (direct != null && direct.type().equals(type)) {
        return new ConstantCallSite(direct);
      }
    }
    try {
      return new ConstantCallSite(adapterFor(plan, symbol, sig, type));
    } catch (ReflectiveOperationException | RuntimeException e) {
      throw new IllegalStateException("REFUSED: cannot link FFI downcall site " + symbol, e);
    }
  }

  /**
   * Bound adapter to {@link MallocOps#invokeForeignPlan} with {@code (plan,
   * symbol, sig)} fixed: collects the call-site parameters into the boxed
   * argument vector and unboxes the {@code Object} result to the call-site
   * return type. Semantics are byte-identical to the per-call path (same
   * cached plan, same errno protocol, same borrow/lease roots).
   */
  private static MethodHandle adapterFor(Object plan, String symbol, String sig, MethodType type)
      throws ReflectiveOperationException {
    MethodHandle scalar = scalarAdapter(plan, symbol, sig, type);
    if (scalar != null) {
      return scalar;
    }
    MethodHandle base =
        MethodHandles.lookup()
            .findStatic(
                MallocOps.class,
                "invokeForeignPlan",
                MethodType.methodType(
                    Object.class, Object.class, String.class, String.class, Object[].class));
    MethodHandle bound = MethodHandles.insertArguments(base, 0, plan, symbol, sig);
    return bound.asCollector(Object[].class, type.parameterCount()).asType(type);
  }

  /**
   * W21-4 specialized 0-4 scalar downcall adapter: when every call-site
   * parameter is an integral lane ({@code int}/{@code long}) and the return
   * is {@code void}/{@code int}/{@code long}, bind {@code (plan, symbol,
   * sig)} into the matching unboxed {@code MallocOps.invokeForeignPlanNL}
   * entry instead of the varargs collector. The unboxed entries carry the
   * exact per-call publish/capture/flush protocol and fall back to the
   * identical boxed path when the plan is ineligible, so C2/Graal inlines
   * the entire downcall chain with zero {@code Object[]} allocation and
   * zero per-argument boxing on the hot integral shapes. Floating-point,
   * pointer/segment, and wider-arity sites keep the generic boxed adapter
   * above: the unboxed {@code mhNL} plan handles are pure-int lanes only
   * (floating/pointer reps are never eligible there), so routing them
   * through longs would change conversion semantics.
   *
   * @return the adapted handle, or {@code null} to keep the boxed adapter
   */
  private static MethodHandle scalarAdapter(Object plan, String symbol, String sig, MethodType type)
      throws ReflectiveOperationException {
    int n = type.parameterCount();
    if (n > 4) {
      return null;
    }
    Class<?> ret = type.returnType();
    if (ret != void.class && ret != int.class && ret != long.class) {
      return null;
    }
    for (Class<?> p : type.parameterArray()) {
      if (p != int.class && p != long.class) {
        return null;
      }
    }
    Class<?>[] longs = new Class<?>[n + 3];
    longs[0] = Object.class;
    longs[1] = String.class;
    longs[2] = String.class;
    java.util.Arrays.fill(longs, 3, longs.length, long.class);
    MethodHandle target =
        MethodHandles.lookup()
            .findStatic(
                MallocOps.class,
                "invokeForeignPlan" + n + "L",
                MethodType.methodType(long.class, longs));
    MethodHandle bound = MethodHandles.insertArguments(target, 0, plan, symbol, sig);
    // int parameters widen, long/int returns narrow, void drops: every leg
    // matches the boxed path's unboxing exactly on integral lanes. An
    // explicit cast (not asType, which rejects long->int narrowing) carries
    // the conversion, exactly like the per-call unboxing it replaces.
    return MethodHandles.explicitCastArguments(bound, type);
  }

  /**
   * Test seam: classify the adapter shape a call-site type would link
   * ({@code "scalar-N"} for the unboxed 0-4 integral path, {@code "boxed"}
   * for the generic varargs collector). No linkage is performed.
   */
  static String adapterShapeForTest(MethodType type) {
    int n = type.parameterCount();
    if (n > 4) {
      return "boxed";
    }
    Class<?> ret = type.returnType();
    if (ret != void.class && ret != int.class && ret != long.class) {
      return "boxed";
    }
    for (Class<?> p : type.parameterArray()) {
      if (p != int.class && p != long.class) {
        return "boxed";
      }
    }
    return "scalar-" + n;
  }
}
