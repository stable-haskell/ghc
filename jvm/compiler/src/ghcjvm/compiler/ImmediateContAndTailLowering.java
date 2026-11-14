// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

/**
 * Wave 22A promotion of the proven ISO-02a winner (ADR 0012 sections 3-4).
 *
 * <p>Depth-bounded direct cross-function tail calls: a known
 * {@code $direct}-capable cross-function tail call {@code f -> g} invokes
 * the callee's {@code $direct} entry directly on the Java stack while
 * {@link ghcjvm.rts.Fiber#tryEnterBoundedTail} grants budget and fuel,
 * falling back to the exact {@code Abi.CONTINUE} bounce otherwise. The
 * budget number itself is RTS-owned ({@link
 * ghcjvm.rts.Capability#TAIL_BUDGET}, resolved from the same property
 * name and clamped to {@value #TAIL_BUDGET_MIN}..{@value
 * #TAIL_BUDGET_MAX}); this class exposes a clamped reader so checks can
 * assert compiler/runtime agreement.
 *
 * <p>Enabled by default; kill switch {@code
 * -Dghcjvm.codegen.boundedDirectTail=false}. The tail budget rides
 * {@code -Dghcjvm.codegen.tailBudget} (default 24).
 *
 * <p>ISO-02b ({@code immediateReturnCont}) is deliberately omitted in
 * Wave 22A: the isolated A/B showed ~1.7x slower {@code tak} from
 * continuation-duplication code bloat vs C2 inlining, so it stays out
 * until a size-gated variant is proven.
 */
public final class ImmediateContAndTailLowering {
  private ImmediateContAndTailLowering() {}

  /** Depth-bounded direct cross-function tail calls (default true). */
  public static final String BOUNDED_DIRECT_TAIL_PROPERTY = "ghcjvm.codegen.boundedDirectTail";

  /** Shared budget property (RTS-resolved; compiler clamps identically). */
  public static final String TAIL_BUDGET_PROPERTY = "ghcjvm.codegen.tailBudget";

  /** Default budget: at most this many nested direct tail frames per dispatch excursion. */
  public static final int TAIL_BUDGET_DEFAULT = 24;

  /** Minimum budget (matches {@code Fiber.MAX_DIRECT_DEPTH} headroom practice). */
  public static final int TAIL_BUDGET_MIN = 16;

  /** Maximum budget (keeps {@code 32 * <frame>} inside small Java stacks). */
  public static final int TAIL_BUDGET_MAX = 32;

  /** Whether known tail calls may invoke {@code $direct} entries directly. */
  public static boolean boundedDirectTail() {
    return Boolean.parseBoolean(
        System.getProperty(BOUNDED_DIRECT_TAIL_PROPERTY, "true"));
  }

  /**
   * Effective tail budget: the {@code ghcjvm.codegen.tailBudget} property
   * (default 24), clamped to [{@value #TAIL_BUDGET_MIN}, {@value
   * #TAIL_BUDGET_MAX}]. Unparsable values fall back to the default rather
   * than refusing the build; out-of-range values clamp. The runtime budget
   * ({@link ghcjvm.rts.Capability#TAIL_BUDGET}) resolves identically.
   */
  public static int tailBudget() {
    int v = TAIL_BUDGET_DEFAULT;
    try {
      v = Integer.parseInt(System.getProperty(TAIL_BUDGET_PROPERTY, "24").trim());
    } catch (NumberFormatException | NullPointerException ignored) {
      v = TAIL_BUDGET_DEFAULT;
    }
    return Math.min(TAIL_BUDGET_MAX, Math.max(TAIL_BUDGET_MIN, v));
  }
}
