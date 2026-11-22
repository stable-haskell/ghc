// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.CallSite;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.util.Set;

/**
 * Wave 32E bootstrap for fault-reverting speculative-thunk-elision {@code
 * invokedynamic} sites (ADR 0012 §1a).
 *
 * <p>Each site carries one {@code CONSTANT_Integer} static argument: the
 * dense speculation slot id assigned by {@link
 * SpeculationProfiler#registerSpeculativeSite}. The bootstrap returns that
 * slot's {@link java.lang.invoke.MutableCallSite}, whose initial target
 * runs the bounded-fuel (16–32 step) fault-reverting fast handle ({@link
 * SpeculationProfiler#fastPath(int)} catching arithmetic / div-zero /
 * bounce / abort with no observable side effects and falling back to the
 * exact lazy {@code Thunk} factory). The call-site type is exactly {@code
 * ()Object}: speculation produces a Haskell heap value (a {@code Con} or
 * the reverted {@code Thunk}), never a raw lane.
 *
 * <p>Non-strict semantics stay 100% exact: any fault during speculation
 * materializes the unevaluated {@code Thunk}, so {@code const 42 (1 `div`
 * 0) == 42} holds bit-for-bit. The site tracks force-rate and abort-rate
 * and flips permanently to the zero-waste lazy fallback (one {@code
 * setTarget} plus {@code syncAll}) once aborts exceed 12.5% or the
 * force-rate drops below 87.5%; a warm {@code >= 99%} site freezes the
 * zero-overhead fast target with no map lookups and no atomic increments.
 */
public final class SpeculativeEvalBootstrap {
  private SpeculativeEvalBootstrap() {}

  /** Bootstrap method names the loader allowlists (ADR 0012 §1a). */
  public static final Set<String> ALLOWED_BOOTSTRAPS = Set.of("bootstrap");

  /** The exact bootstrap descriptor {@link Loader} allowlists. */
  public static final String BOOTSTRAP_DESC =
      "(Ljava/lang/invoke/MethodHandles$Lookup;Ljava/lang/String;"
          + "Ljava/lang/invoke/MethodType;I)Ljava/lang/invoke/CallSite;";

  /** The exact call-site type guest code emits: {@code ()Object}. */
  public static final MethodType CALLSITE_TYPE = MethodType.methodType(Object.class);

  /**
   * Resolve one speculative site.
   *
   * @param lookup the guest lookup (unused beyond linkage; the site state
   *     lives in {@link SpeculationProfiler}, never in guest reach)
   * @param name the {@code invokedynamic} name ( informational only)
   * @param type must equal {@link #CALLSITE_TYPE} ({@code ()Object})
   * @param slot the dense speculation slot id
   * @return the slot's fault-reverting {@code MutableCallSite}
   */
  public static CallSite bootstrap(
      MethodHandles.Lookup lookup, String name, MethodType type, int slot) {
    if (!CALLSITE_TYPE.equals(type)) {
      throw new BootstrapMethodError(
          "SpeculativeEvalBootstrap call-site type must be ()Object, got " + type);
    }
    try {
      return SpeculationProfiler.callSiteForSlot(slot);
    } catch (IllegalArgumentException | IllegalStateException e) {
      throw new BootstrapMethodError("unknown speculation slot " + slot, e);
    }
  }
}
