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
   * #scalarAdapter} used to resolve reflectively per site. Indices {@code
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

  // Note [W291 FFI Downcall Memo RCA]: the w288-e09 single-entry
  // {@code volatile Object[]} plan-site memo is removed. On Graal it
  // regressed ffi-downcall-upcall (+127%) and foreignptr-finalize
  // (+47%): every miss allocated an {@code Object[5]} plus a boxed
  // {@code Integer} arity and published it with a volatile fence, hits
  // paid polymorphic {@code equals}/{@code (Integer)} unboxing through
  // {@code Object[]} elements, and alternating downcall shapes (the
  // downcall/upcall working set) thrash a one-entry memo into a miss on
  // every link. The authoritative caches below ({@code MallocOps} plan
  // cache, verified-leaf cache, static-final pinned handles) already
  // memoize with monomorphic typed keys, so {@code planSite} links
  // allocation-free direct resolution exactly as before w288-e09.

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
    // W279 pin-first: an exact pinned critical row (Note [Pinned
    // critical handles] in UnsafeFfiFastPath) binds its pre-bound
    // static-final handle directly, skipping the plan-cache resolution
    // and verified-leaf probe entirely. Same errno-free leaf class the
    // verified-leaf leg below binds directly; any row disagreement
    // (sig/type/symbol) falls through to the plan path unchanged.
    MethodHandle pinned = UnsafeFfiFastPath.pinnedHandle(symbol, sig, type);
    if (pinned != null) {
      return new ConstantCallSite(pinned);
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
        return new ConstantCallSite(exact);
      }
      MethodHandle direct = MallocOps.planLeafHandle(plan, arity);
      if (direct != null) {
        if (direct.type().equals(type)) {
          return new ConstantCallSite(direct);
        }
        // W29B: W21-4 emits 32-bit FFI sites as (int)int, so a verified
        // 32-bit C leaf never matches the (long)long handle exactly and
        // used to fall through to scalarAdapter (errno-segment lookup and
        // checkPostCall on every call). Adapt the same verified handle
        // directly: int/long params and void/int/long returns convert
        // exactly like invokeForeignPlan<N>L plus scalarAdapter (int
        // widens by sign-extension, long narrows by low-bit truncation,
        // void drops; the in-handle narrow-return mask already
        // zero-extends unsigned lanes), so the site keeps 100% of the
        // direct-binding semantics with zero per-call carrier work.
        MethodHandle adapted = adaptVerifiedLeaf(direct, type, arity);
        if (adapted != null) {
          return new ConstantCallSite(adapted);
        }
      }
    }
    try {
      return new ConstantCallSite(adapterFor(plan, symbol, sig, type));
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
   * the site is not eligible. Eligibility mirrors {@link #scalarAdapter}:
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
    // W20-2 exact all-long/long-return 0..6 shape first (no conversion at
    // all), then the W21-4 0-4 integral (int/long params, void/int/long
    // return) shape: disjoint eligibility except the all-long/long 0..4
    // overlap, where both bind the same MallocOps.invokeForeignPlanNL
    // entry with identical semantics. Restored verbatim by w291-e02
    // (See Note [W291 FFI Downcall Memo RCA]): the w288 merged scan
    // fused both legs into one oversized method hosting the boxed
    // collector branch, defeating Graal inlining of the link path.
    MethodHandle unboxed = unboxedAdapterFor(plan, symbol, sig, type);
    if (unboxed != null) {
      return unboxed;
    }
    MethodHandle scalar = scalarAdapter(plan, symbol, sig, type);
    if (scalar != null) {
      return scalar;
    }
    // See Note [FfiDowncall cached adapter bases]: the base is the exact
    // reflectively resolved entry, bound here per site.
    MethodHandle bound = MethodHandles.insertArguments(BOXED_BASE, 0, plan, symbol, sig);
    return bound.asCollector(Object[].class, type.parameterCount()).asType(type);
  }

  /**
   * W20-2: zero-box adapter for arity {@code 0..6} scalar {@code long}-lane
   * call sites, or {@code null} when the site is not eligible (non-{@code
   * long} lanes, wrong arity, or no pre-adapted unboxed handle on the
   * plan). Binds {@code MallocOps.invokeForeignPlan<N>L} with {@code
   * (plan, symbol, sig)} fixed, leaving exactly {@code (long x arity) ->
   * long}.
   *
   * <p>B3: the base comes from the cached {@link #UNBOXED_BASES} table (See
   * Note [FfiDowncall cached adapter bases]) instead of a per-site
   * reflective {@code findStatic}: linking a site performs zero descriptor
   * parsing, zero reflective resolution, and zero {@code MethodType}
   * allocation. Eligibility is the cached plan handle itself ({@link
   * MallocOps#directUnboxedHandle}), which answers the exact handle the old
   * per-arm {@code hasUnboxedNL} guards tested. The bound handle is
   * bit-identical to the reflectively resolved one (same target, same bound
   * prefix), so per-call errno, borrow, and conversion semantics are
   * unchanged.
   */
  private static MethodHandle unboxedAdapterFor(
      Object plan, String symbol, String sig, MethodType type) {
    int arity = type.parameterCount();
    if (arity < 0 || arity > 6 || type.returnType() != long.class) {
      return null;
    }
    for (int i = 0; i < arity; i++) {
      if (type.parameterType(i) != long.class) {
        return null;
      }
    }
    if (MallocOps.directUnboxedHandle(plan, arity) == null) {
      return null;
    }
    // See Note [FfiDowncall cached adapter bases]: the base is the exact
    // reflectively resolved entry, bound here per site.
    MethodHandle bound = MethodHandles.insertArguments(UNBOXED_BASES[arity], 0, plan, symbol, sig);
    // Exact shape check: the bound handle must already be
    // (long x arity) -> long with no further conversion, so C2 keeps a
    // constant unboxed target.
    return bound.type().equals(type) ? bound : null;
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
    if (!isIntegralLane(type, n)) {
      return null;
    }
    // See Note [FfiDowncall cached adapter bases]: the base is the exact
    // reflectively resolved entry, bound here per site.
    MethodHandle target = UNBOXED_BASES[n];
    MethodHandle bound = MethodHandles.insertArguments(target, 0, plan, symbol, sig);
    // int parameters widen, long/int returns narrow, void drops: every leg
    // matches the boxed path's unboxing exactly on integral lanes. An
    // explicit cast (not asType, which rejects long->int narrowing) carries
    // the conversion, exactly like the per-call unboxing it replaces.
    return MethodHandles.explicitCastArguments(bound, type);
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
