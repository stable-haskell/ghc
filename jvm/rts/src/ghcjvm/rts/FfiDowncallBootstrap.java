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

  /**
   * The one exact bootstrap descriptor, mirrored by the compiler ({@code
   * Codegen#bsmForFfiArity}) and the allowlist in {@link Loader}: {@code
   * (Lookup, String, MethodType, String) CallSite} where the trailing
   * {@code String} is the FFI signature.
   */
  public static final String BOOTSTRAP_DESC =
      "(Ljava/lang/invoke/MethodHandles$Lookup;Ljava/lang/String;Ljava/lang/invoke/MethodType;Ljava/lang/String;)Ljava/lang/invoke/CallSite;";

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
   * Bound adapter for the call-site type. When the call-site type is the
   * zero-box scalar shape {@code (long x arity) -> long} and the cached
   * plan carries the matching pre-adapted unboxed handle ({@code mh0L} ..
   * {@code mh6L}), the site binds directly to {@code
   * MallocOps.invokeForeignPlan<N>L} with {@code (plan, symbol, sig)} fixed:
   * no caller-side {@code Object[]} and no per-argument {@code Long}
   * boxing, with the exact boxed-plan errno and borrow semantics. Every
   * other shape (pointer lanes, mismatched types, unplannable symbols)
   * falls back to the boxed {@link MallocOps#invokeForeignPlan} adapter
   * below, which is byte-identical to the per-call path.
   *
   * <p>Either way the returned handle is a compile-time {@code
   * ConstantCallSite} constant, so HotSpot C2 sees the FFM downcall target
   * (or the plan-call adapter) as a constant and can inline the downcall
   * into machine registers.
   */
  private static MethodHandle adapterFor(Object plan, String symbol, String sig, MethodType type)
      throws ReflectiveOperationException {
    MethodHandle unboxed = unboxedAdapterFor(plan, symbol, sig, type);
    if (unboxed != null) {
      return unboxed;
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
   * W20-2: zero-box adapter for arity {@code 0..6} scalar {@code long}-lane
   * call sites, or {@code null} when the site is not eligible (non-{@code
   * long} lanes, wrong arity, or no pre-adapted unboxed handle on the
   * plan). Binds {@code MallocOps.invokeForeignPlan<N>L} with {@code
   * (plan, symbol, sig)} fixed, leaving exactly {@code (long x arity) ->
   * long}.
   */
  private static MethodHandle unboxedAdapterFor(
      Object plan, String symbol, String sig, MethodType type) {
    int arity = type.parameterCount();
    if (arity < 0 || arity > 6 || type.returnType() != long.class) {
      return null;
    }
    for (Class<?> pt : type.parameterList()) {
      if (pt != long.class) {
        return null;
      }
    }
    String name;
    MethodType target;
    switch (arity) {
      case 0 -> {
        if (!MallocOps.hasUnboxed0L(plan)) {
          return null;
        }
        name = "invokeForeignPlan0L";
        target =
            MethodType.methodType(
                long.class, Object.class, String.class, String.class);
      }
      case 1 -> {
        if (!MallocOps.hasUnboxed1L(plan)) {
          return null;
        }
        name = "invokeForeignPlan1L";
        target =
            MethodType.methodType(
                long.class, Object.class, String.class, String.class, long.class);
      }
      case 2 -> {
        if (!MallocOps.hasUnboxed2L(plan)) {
          return null;
        }
        name = "invokeForeignPlan2L";
        target =
            MethodType.methodType(
                long.class,
                Object.class,
                String.class,
                String.class,
                long.class,
                long.class);
      }
      case 3 -> {
        if (!MallocOps.hasUnboxed3L(plan)) {
          return null;
        }
        name = "invokeForeignPlan3L";
        target =
            MethodType.methodType(
                long.class,
                Object.class,
                String.class,
                String.class,
                long.class,
                long.class,
                long.class);
      }
      case 4 -> {
        if (!MallocOps.hasUnboxed4L(plan)) {
          return null;
        }
        name = "invokeForeignPlan4L";
        target =
            MethodType.methodType(
                long.class,
                Object.class,
                String.class,
                String.class,
                long.class,
                long.class,
                long.class,
                long.class);
      }
      case 5 -> {
        if (!MallocOps.hasUnboxed5L(plan)) {
          return null;
        }
        name = "invokeForeignPlan5L";
        target =
            MethodType.methodType(
                long.class,
                Object.class,
                String.class,
                String.class,
                long.class,
                long.class,
                long.class,
                long.class,
                long.class);
      }
      case 6 -> {
        if (!MallocOps.hasUnboxed6L(plan)) {
          return null;
        }
        name = "invokeForeignPlan6L";
        target =
            MethodType.methodType(
                long.class,
                Object.class,
                String.class,
                String.class,
                long.class,
                long.class,
                long.class,
                long.class,
                long.class,
                long.class);
      }
      default -> {
        return null;
      }
    }
    try {
      MethodHandle base = MethodHandles.lookup().findStatic(MallocOps.class, name, target);
      MethodHandle bound = MethodHandles.insertArguments(base, 0, plan, symbol, sig);
      // Exact shape check: the bound handle must already be
      // (long x arity) -> long with no further conversion, so C2 keeps a
      // constant unboxed target.
      return bound.type().equals(type) ? bound : null;
    } catch (ReflectiveOperationException | RuntimeException e) {
      return null;
    }
  }
}
