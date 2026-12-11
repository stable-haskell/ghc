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
 *   <li>When the plan is a verified leaf and the call-site type is an
 *       integral/{@code void} scalar shape (W21-4 {@code int} lanes), the
 *       site binds the same handle through an {@code
 *       explicitCastArguments} adaptation with identical conversions, so
 *       32-bit C leaves skip the scalar adapter's per-call carrier
 *       work.</li>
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
 *
 * <p>Note [FfiDowncall cached adapter bases]
 *
 * <p>Linking one site used to run three reflective {@code findStatic}
 * lookups ({@code invokeForeignPlan} plus one {@code invokeForeignPlanNL})
 * before binding anything. The targets never change (they are the exact
 * {@code MallocOps} entries above, resolved against the same class), so
 * they are resolved once here at class init and every site binds from the
 * constants (See Note [FfiDowncall cached adapter bases]). Link-time work
 * per site drops to two {@code insertArguments} applications plus one
 * conversion; every bound handle is bit-identical to the reflectively
 * resolved one (same target, same bound prefix, same conversion), so
 * per-call errno, borrow, and conversion semantics are unchanged. A
 * missing entry fails class init loudly rather than linking a wrong
 * target.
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
      "bootstrapPlan6",
      "bootstrapIsVerifiedLeaf");

  /**
   * The one exact bootstrap descriptor, mirrored by the compiler ({@code
   * Codegen#bsmForFfiArity}) and the allowlist in {@link Loader}: {@code
   * (Lookup, String, MethodType, String) CallSite} where the trailing
   * {@code String} is the FFI signature.
   */
  public static final String BOOTSTRAP_DESC =
      "(Ljava/lang/invoke/MethodHandles$Lookup;Ljava/lang/String;Ljava/lang/invoke/MethodType;Ljava/lang/String;)Ljava/lang/invoke/CallSite;";

  private FfiDowncallBootstrap() {}

  /**
   * Cached adapter bases (See Note [FfiDowncall cached adapter bases]): the
   * exact {@code MallocOps} entries {@link #adapterFor} and {@link
   * #adapterFor} used to resolve reflectively per site. Indices {@code
   * 0..6} hold {@code invokeForeignPlan0L..6L} with the {@code (plan,
   * symbol, sig)} prefix still unbound.
   */
  private static final MethodHandle BOXED_BASE;
  private static final MethodHandle[] UNBOXED_BASES;

  static {
    try {
      MethodHandles.Lookup lk = MethodHandles.lookup();
      BOXED_BASE =
          lk.findStatic(
              MallocOps.class,
              "invokeForeignPlan",
              MethodType.methodType(
                  Object.class, Object.class, String.class, String.class, Object[].class));
      MethodHandle[] bases = new MethodHandle[7];
      for (int n = 0; n <= 6; n++) {
        Class<?>[] longs = new Class<?>[n + 3];
        longs[0] = Object.class;
        longs[1] = String.class;
        longs[2] = String.class;
        java.util.Arrays.fill(longs, 3, longs.length, long.class);
        bases[n] =
            lk.findStatic(
                MallocOps.class,
                "invokeForeignPlan" + n + "L",
                MethodType.methodType(long.class, longs));
      }
      UNBOXED_BASES = bases;
    } catch (ReflectiveOperationException e) {
      throw new ExceptionInInitializerError(e);
    }
  }

  /** Test seam: the cached adapter bases are installed (See Note [FfiDowncall cached adapter bases]). */
  static boolean hasCachedBasesForTest() {
    if (BOXED_BASE == null || UNBOXED_BASES == null || UNBOXED_BASES.length != 7) {
      return false;
    }
    for (MethodHandle h : UNBOXED_BASES) {
      if (h == null) {
        return false;
      }
    }
    return true;
  }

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
   * Note [W288 FFI Condy Fast Binding]: single-entry memo of the most
   * recently linked {@code {symbol, sig, type, CallSite}} quadruple,
   * published through one volatile reference. Programs link the same
   * downcall shape from many classes, and every repeat used to re-run
   * the pinned probe, re-resolve the plan, and rebuild identical
   * adapters. A memo hit costs one volatile read plus identity/fast
   * equals checks and returns the identical {@code CallSite} instance.
   * Only sites whose resolution is final are memoized: pinned sites
   * (static-final handles, never re-linked) and sites linked against a
   * non-null resolved plan. A null-plan adapter site is never memoized,
   * so a later library registration still upgrades the next link to the
   * direct verified-leaf binding. Pure hint: any miss falls through to
   * the authoritative resolution below, verdict-identical.
   */
  private static volatile Object[] lastPlanSite;

  /** Drop the memo (See Note [W288 FFI Condy Fast Binding]): called with
   * every verified-leaf cache flush so a shadowing library can never
   * keep serving its shadowed plan through a memoized site. */
  static void clearPlanSiteMemo() {
    lastPlanSite = null;
  }

  private static CallSite memoizePlanSite(
      String symbol, String sig, MethodType type, int arity, CallSite site) {
    lastPlanSite = new Object[] {symbol, sig, type, arity, site};
    return site;
  }

  /**
   * Link one FFI downcall site. A verified leaf whose pristine exact-type
   * handle matches {@code type} binds directly with zero adapters; a
   * verified leaf whose unboxed handle matches {@code type} exactly binds
   * directly; a verified leaf on an integral/{@code void} scalar shape
   * also binds directly through an
   * {@link MethodHandles#explicitCastArguments} adaptation of the same
   * handle (identical conversions to the {@code invokeForeignPlan<N>L}
   * scalar path, but with no per-call errno/carrier work); everything else
   * binds the boxed-plan adapter (identical errno/borrow semantics,
   * resolved through the same cached plan the per-call path would use).
   */
  private static CallSite planSite(String symbol, MethodType type, String sig, int arity) {
    if (symbol == null || symbol.isEmpty() || type == null || sig == null) {
      throw new IllegalArgumentException("REFUSED: malformed FFI downcall site");
    }
    // See Note [W288 FFI Condy Fast Binding].
    Object[] memo = lastPlanSite;
    if (memo != null
        && symbol.equals(memo[0])
        && sig.equals(memo[1])
        && type.equals(memo[2])
        && arity == (Integer) memo[3]) {
      return (CallSite) memo[4];
    }
    // W279 pin-first: an exact pinned critical row (Note [Pinned
    // critical handles] in UnsafeFfiFastPath) binds its pre-bound
    // static-final handle directly, skipping the plan-cache resolution
    // and verified-leaf probe entirely. Same errno-free leaf class the
    // verified-leaf leg below binds directly; any row disagreement
    // (sig/type/symbol) falls through to the plan path unchanged.
    MethodHandle pinned = UnsafeFfiFastPath.pinnedHandle(symbol, sig, type);
    if (pinned != null) {
      return memoizePlanSite(symbol, sig, type, arity, new ConstantCallSite(pinned));
    }
    Object plan = null;
    try {
      plan = MallocOps.resolveDowncallPlan(symbol, sig);
    } catch (RuntimeException ignored) {
      // Unresolvable here still links: the adapter falls back to
      // invokeForeign with identical loud refusal at call time.
    }
    if (plan != null && MallocOps.planIsVerifiedLeaf(plan)) {
      // W34V: prefer the plan's pristine exact-type critical(false) handle
      // whenever it already has the call-site type (e.g. a word32 leaf
      // against an (int)int site): zero MethodHandle adapters on the site.
      MethodHandle exact = MallocOps.planExactLeafHandle(plan, type);
      if (exact != null) {
        return memoizePlanSite(symbol, sig, type, arity, new ConstantCallSite(exact));
      }
      MethodHandle direct = MallocOps.planLeafHandle(plan, arity);
      if (direct != null) {
        if (direct.type().equals(type)) {
          return memoizePlanSite(symbol, sig, type, arity, new ConstantCallSite(direct));
        }
        // W29B: W21-4 emits 32-bit FFI sites as (int)int, so a verified
        // 32-bit C leaf never matches the (long)long handle exactly and
        // used to fall through to the scalar adapter (errno-segment lookup and
        // checkPostCall on every call). Adapt the same verified handle
        // directly: int/long params and void/int/long returns convert
        // exactly like invokeForeignPlan<N>L plus the scalar adapter (int
        // widens by sign-extension, long narrows by low-bit truncation,
        // void drops; the in-handle narrow-return mask already
        // zero-extends unsigned lanes), so the site keeps 100% of the
        // direct-binding semantics with zero per-call carrier work.
        MethodHandle adapted = adaptVerifiedLeaf(direct, type, arity);
        if (adapted != null) {
          return memoizePlanSite(symbol, sig, type, arity, new ConstantCallSite(adapted));
        }
      }
    }
    try {
      CallSite site = new ConstantCallSite(adapterFor(plan, symbol, sig, type));
      // See Note [W288 FFI Condy Fast Binding]: only a resolved-plan
      // site is final; a null-plan adapter must stay unmemoized so a
      // later library registration can still upgrade the next link.
      return plan != null ? memoizePlanSite(symbol, sig, type, arity, site) : site;
    } catch (ReflectiveOperationException | RuntimeException e) {
      throw coldLinkFailed(symbol, e);
    }
  }

  /** Cold link-failure refusal: message byte-identical, built off the link path. */
  private static IllegalStateException coldLinkFailed(String symbol, Throwable cause) {
    return new IllegalStateException("REFUSED: cannot link FFI downcall site " + symbol, cause);
  }

  /**
   * W29B: adapt a verified leaf's {@code (long x arity) -> long} handle to
   * an integral/{@code void} scalar call-site type, or {@code null} when
   * the site is not eligible. Eligibility mirrors the scalar leg of {@link #adapterFor}:
   * {@code parameterCount() == arity}, every parameter {@code int} or
   * {@code long}, return {@code void}, {@code int}, or {@code long}. The
   * conversion is {@link MethodHandles#explicitCastArguments} over the
   * same canonical long lanes the scalar path uses, so signed/unsigned
   * 8/16/32/64-bit boundary values agree bit-for-bit.
   */
  private static MethodHandle adaptVerifiedLeaf(
      MethodHandle direct, MethodType type, int arity) {
    if (direct == null || type == null || type.parameterCount() != arity) {
      return null;
    }
    Class<?> ret = type.returnType();
    if (ret != void.class && ret != int.class && ret != long.class) {
      return null;
    }
    if (!isIntegralLane(type, arity)) {
      return null;
    }
    try {
      return MethodHandles.explicitCastArguments(direct, type);
    } catch (RuntimeException e) {
      return null;
    }
  }

  /**
   * W29AL: link one {@code $jvmDirect} verified-leaf guard site. The site
   * carries the C symbol as its {@code invokedynamic} name, the {@code
   * ()boolean} type, and the FFI signature as its single {@code
   * CONSTANT_String} bootstrap argument (the exact shape {@link Loader}
   * allowlists for this owner), so no loader change is needed. The verdict
   * comes from {@link MallocOps#isVerifiedLeafPlan}, which resolves through
   * {@link MallocOps#resolveDowncallPlan}: the guard links the identical
   * verdict {@code bootstrapPlanN} binds, even when this site links one
   * instruction earlier. The {@code ConstantCallSite} folds to a constant
   * for HotSpot C2, dead-code-eliminating the guarded {@code
   * MallocOps#checkPostCall} gates for verified leaves; every other symbol
   * keeps the fully gated sequence with identical semantics.
   */
  public static CallSite bootstrapIsVerifiedLeaf(
      MethodHandles.Lookup caller, String name, MethodType type, String sig) {
    boolean leaf = false;
    try {
      leaf = MallocOps.isVerifiedLeafPlan(name, sig);
    } catch (RuntimeException ignored) {
      // Fail closed: an unresolvable pair keeps the gated sequence.
    }
    return new ConstantCallSite(MethodHandles.constant(boolean.class, leaf));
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
    // Note [W288 FFI Condy Fast Binding]: one indexed lane scan computes
    // both eligibility flags the W20-2 unboxed leg (all-long params,
    // long return, arity 0..6, plan carries directUnboxedHandle) and the
    // W21-4 scalar leg (int/long params, void/int/long return, arity
    // 0..4) need, instead of rescanning the parameter list per leg.
    // Dispatch order and bindings are unchanged: unboxed first (zero
    // conversion), then scalar (explicitCastArguments over the same
    // MallocOps.invokeForeignPlanNL entry, which itself falls back to
    // the boxed path when the plan is ineligible, so zero Object[] and
    // zero per-argument boxing on every integral shape), then boxed.
    int n = type.parameterCount();
    Class<?> ret = type.returnType();
    boolean allLong = ret == long.class && n <= 6;
    boolean integral = n <= 4 && (ret == void.class || ret == int.class || ret == long.class);
    for (int i = 0; integral || allLong; i++) {
      if (i >= n) {
        break;
      }
      Class<?> p = type.parameterType(i);
      if (p != long.class) {
        allLong = false;
      }
      if (p != int.class && p != long.class) {
        integral = false;
      }
    }
    if (allLong && MallocOps.directUnboxedHandle(plan, n) != null) {
      // See Note [FfiDowncall cached adapter bases]: the base is the exact
      // reflectively resolved entry, bound here per site.
      MethodHandle bound = MethodHandles.insertArguments(UNBOXED_BASES[n], 0, plan, symbol, sig);
      if (bound.type().equals(type)) {
        return bound;
      }
    }
    if (integral) {
      MethodHandle target = UNBOXED_BASES[n];
      MethodHandle bound = MethodHandles.insertArguments(target, 0, plan, symbol, sig);
      // int parameters widen, long/int returns narrow, void drops: every
      // leg matches the boxed path's unboxing exactly on integral lanes.
      return MethodHandles.explicitCastArguments(bound, type);
    }
    // See Note [FfiDowncall cached adapter bases]: the base is the exact
    // reflectively resolved entry, bound here per site.
    MethodHandle bound = MethodHandles.insertArguments(BOXED_BASE, 0, plan, symbol, sig);
    return bound.asCollector(Object[].class, n).asType(type);
  }

  /**
   * Shared integral-lane check (indexed, allocation-free): every one of the
   * {@code arity} parameters is {@code int} or {@code long}. Replaces the
   * per-site {@code parameterArray}/{@code parameterList} copies in the
   * link guards with indexed {@code parameterType} reads.
   */
  private static boolean isIntegralLane(MethodType type, int arity) {
    if (type.parameterCount() != arity) {
      return false;
    }
    for (int i = 0; i < arity; i++) {
      Class<?> p = type.parameterType(i);
      if (p != int.class && p != long.class) {
        return false;
      }
    }
    return true;
  }


  /**
   * Test seam (B3): the cached unboxed adapter base for {@code arity}, or
   * {@code null} when out of range. The bases are the exact reflectively
   * resolved {@code MallocOps.invokeForeignPlan<N>L} entries (See Note
   * [FfiDowncall cached adapter bases]).
   */
  static MethodHandle unboxedCachedBaseForTest(int arity) {
    if (arity < 0 || arity >= UNBOXED_BASES.length) {
      return null;
    }
    return UNBOXED_BASES[arity];
  }

  /**
   * Hoisted shape names for {@link #adapterShapeForTest}, so the seam
   * indexes instead of concatenating.
   */
  private static final String[] SCALAR_NAMES = {
    "scalar-0", "scalar-1", "scalar-2", "scalar-3", "scalar-4",
  };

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
    if (!isIntegralLane(type, n)) {
      return "boxed";
    }
    return SCALAR_NAMES[n];
  }
}
