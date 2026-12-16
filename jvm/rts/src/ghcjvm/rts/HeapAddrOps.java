// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Bounded JVM identity-roundtrip for {@code anyToAddr#} / {@code addrToAny#}
 * (Goal 0028 heap-address slice, HEAPADDR-PROFILE).
 *
 * <p>Pinned shapes (GHC 9.14 {@code primops.txt.pp}): {@code anyToAddr# :: a
 * -> State# RealWorld -> (# State# RealWorld, Addr# #)} and {@code addrToAny#
 * :: Addr# -> (# a_levpoly #)}; native lowers both to a raw identity move
 * ({@code StgToCmm/Prim.hs}: {@code r=(W_)a} / {@code r=(P_)a}, no force, no
 * chase). This slice is that move, bounded: no native addresses, no
 * StablePtr, no fake integers, no global registry, no entering, no chasing,
 * no canonicalizing.
 *
 * <p>{@link #fromValue} wraps the EXACT original object in a {@link
 * Addr.Profile#MANAGED} address (zero offset, opaque private anchor); {@link
 * #toValue} is the zero-offset inverse only, returning the identical original
 * ({@code ==}). The input is already evaluated and is never forced:
 * constructors, functions/PAPs, and thunks are all accepted as opaque
 * identity, and a throwing or unevaluated thunk passes through untouched
 * (mutable-cell carriers MutVar/MVar/TVar/Weak included: ghc-heap
 * traversal boxes every one of them through this primop)
 * (its code never runs, its state never read). Everything else refuses
 * loudly with {@code REFUSED}: null, {@link Addr}, {@link VecCarrier},
 * numerics, and every other unboxed or non-closure carrier. The refusal
 * leaves the input untouched.
 *
 * <p>The {@link Addr} guards stay authoritative: managed addresses have no
 * machine word (numeric/ordered uses refuse), no memory (native/memory uses
 * refuse), pointer stores refuse managed targets pre-mutation, and {@link
 * WeakTrace} stops before the anchor (physically strong, semantically
 * invisible). This class adds no guard of its own around those uses.
 *
 * <p>Status entries ({@link #anyToAddr}, {@link #addrToAny}) map every
 * refusal to {@link Abi#FAULT} with the {@code REFUSED} diagnostic, so
 * generated code dispatches and never observes an uncaught Java exception
 * (the {@code closureSize#} straight-line precedent: no bounce, no resume
 * frame, no parking). Results arrive in {@code f.r[0]}; like {@code
 * deRefWeak#}, stale registers are otherwise left alone.
 */
public final class HeapAddrOps {
  private HeapAddrOps() {}

  /**
   * {@code anyToAddr#}: wrap a lifted heap closure in a managed identity
   * address (zero offset).
   *
   * <p>Accepted input is exactly {@link Con}, {@link Thunk}, {@link Pap},
   * {@link HsArray}, {@link ByteArray}, {@link MutVar}, {@link MVar},
   * {@link TVar}, {@link Weak}, or a bare {@link Abi#FUNCTION} {@link Info} entry
   * (constructors, functions via {@code Pap.ofFunction} or a bare entry
   * descriptor, PAPs, thunks, and the remaining lifted heap-object carriers
   * — constructor-only would be wrong, and every accepted shape is opaque
   * identity here, never entered). No force, no chase, no info/state read:
   * the wrapper anchors the exact object behind {@link Addr#managedAddr}.
   *
   * @param value the already-evaluated closure; never forced, never entered
   * @return a {@link Addr.Profile#MANAGED} address anchoring {@code value}
   * @throws IllegalStateException with {@code REFUSED} on null or any
   *     non-closure carrier (Addr, vector, numeric, unboxed, StablePtr,
   *     cell, or JDK value); the input is untouched
   */
  public static Addr fromValue(Object value) {
    // See Note [HeapAddrOps carrier admission] on the class javadoc list:
    // every genuine heap-object carrier anchors identically; a bare
    // FUNCTION Info is the entry descriptor a function value rides in
    // eager/direct lanes (mirroring ContinuationOps.applicable), while
    // non-FUNCTION descriptors are metadata, never closures.
    if (value instanceof Con || value instanceof Thunk || value instanceof Pap
        || value instanceof HsArray || value instanceof ByteArray
        || value instanceof MutVar || value instanceof MVar || value instanceof TVar
        || value instanceof Weak
        || (value instanceof Info info && info.kind == Abi.FUNCTION && info.code != null)) {
      return Addr.managedAddr(value);
    }
    throw failFromValue(value);
  }

  /**
   * {@code addrToAny#}: the zero-offset inverse of {@link #fromValue}.
   *
   * <p>Provenance-checked: the input must be {@link Addr.Profile#MANAGED}
   * with the opaque anchor ({@link Addr#anchorReferent} refuses anything
   * else loudly) and the token must be 0 (a displaced address cannot
   * invert). Returns the EXACT original ({@code ==}).
   *
   * @param addr the managed identity address; null, PURE, STATIC, NATIVE,
   *     displaced, and invalid-provenance inputs refuse
   * @return the exact anchored original
   * @throws IllegalStateException with {@code REFUSED} on every rejected input
   */
  public static Object toValue(Addr addr) {
    if (addr == null) {
      throw new IllegalStateException("REFUSED: addrToAny# with null Addr");
    }
    if (addr.profile() != Addr.Profile.MANAGED) {
      throw failProfile(addr.profile());
    }
    if (addr.token != 0L) {
      throw failToken(addr.token);
    }
    try {
      return Addr.anchorReferent(addr);
    } catch (IllegalStateException provenance) {
      // The frozen accessor owns the provenance verdict; this slice only
      // attributes it to the primop (uniform REFUSED + addrToAny# needle).
      throw new IllegalStateException(
          "REFUSED: addrToAny# requires a MANAGED Addr with an opaque anchor", provenance);
    }
  }

  /**
   * Status entry for {@code anyToAddr#}: {@code a -> State# -> (# State#,
   * Addr# #)}. The address arrives in {@code f.r[0]} on {@link Abi#RETURN};
   * refusals arrive as {@link Abi#FAULT} with the {@code REFUSED}
   * diagnostic. Straight-line: never bounces, never parks.
   *
   * @param f the running fiber; non-null
   * @param value the closure to wrap; never entered
   * @return {@link Abi#RETURN} or {@link Abi#FAULT}
   * @throws NullPointerException when {@code f} is null
   */
  public static int anyToAddr(Fiber f, Object value) {
    if (f == null) {
      throw new NullPointerException("HeapAddrOps.anyToAddr fiber");
    }
    final Addr addr;
    try {
      addr = fromValue(value);
    } catch (IllegalStateException refused) {
      return f.fault(refused.getMessage());
    }
    f.r[0] = addr;
    return Abi.RETURN;
  }

  /**
   * Status entry for {@code addrToAny#}: {@code Addr# -> (# a_levpoly #)}.
   * The exact original arrives in {@code f.r[0]} on {@link Abi#RETURN};
   * non-Addr carriers (StablePtr, strings, closures, null, anything
   * without provenance) and non-invertible addresses arrive as {@link
   * Abi#FAULT} with the {@code REFUSED} diagnostic. Straight-line: never
   * bounces, never parks.
   *
   * @param f the running fiber; non-null
   * @param carrier the address to invert; must be an {@link Addr}
   * @return {@link Abi#RETURN} or {@link Abi#FAULT}
   * @throws NullPointerException when {@code f} is null
   */
  public static int addrToAny(Fiber f, Object carrier) {
    if (f == null) {
      throw new NullPointerException("HeapAddrOps.addrToAny fiber");
    }
    if (!(carrier instanceof Addr addr)) {
      return faultNotAddr(f, carrier);
    }
    final Object original;
    try {
      original = toValue(addr);
    } catch (IllegalStateException refused) {
      return f.fault(refused.getMessage());
    }
    f.r[0] = original;
    return Abi.RETURN;
  }

  private static String describe(Object o) {
    return o == null ? "null" : o.getClass().getName();
  }

  /**
   * Cold refusal builders (B3 inline-budget outlining): every refusal string
   * concatenation lives here, never on the hot wrap/unwrap paths, so the
   * entries carry zero {@code invokedynamic} string concats. Messages are
   * byte-identical to the pre-B3 inline strings.
   */
  private static IllegalStateException failFromValue(Object value) {
    return new IllegalStateException("REFUSED: anyToAddr# requires a lifted heap closure"
        + " (constructor, function/PAP, or thunk; never forced), got "
        + describe(value));
  }

  private static IllegalStateException failProfile(Addr.Profile profile) {
    return new IllegalStateException(
        "REFUSED: addrToAny# requires a MANAGED Addr, got " + profile);
  }

  private static IllegalStateException failToken(long token) {
    return new IllegalStateException(
        "REFUSED: addrToAny# requires the zero-offset identity origin, got token "
            + token);
  }

  private static int faultNotAddr(Fiber f, Object carrier) {
    return f.fault("REFUSED: addrToAny# requires an Addr# carrier, got " + describe(carrier));
  }
}
