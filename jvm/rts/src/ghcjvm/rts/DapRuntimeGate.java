// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MutableCallSite;
import java.util.Collections;
import java.util.Set;
import java.util.concurrent.ConcurrentHashMap;

/**
 * Zero-overhead debug-trap gate for {@code ghcd --dap} (PRD Part II, Slice 4).
 *
 * <p>Modeled directly on {@link CausalJfrTelemetry#isEnabledFast()}: one
 * {@code MutableCallSite}-backed constant boolean. While no {@code --dap} trap
 * or stepper is armed, C2/Graal constant-folds {@link #isArmedFast()} to zero
 * machine instructions on the {@code $jvmDirect} / {@code $pureRec} /
 * {@code $direct} prologue bounce check, so untraced {@link Fiber}s run at
 * full JIT speed (S6: {@code 0%} slowdown vs the no-debugger baseline).
 * Arming the gate invalidates only the dependent nmethods (via the
 * {@code SwitchPoint}-style target swap plus {@link MutableCallSite#syncAll}
 * fence); breakpoint toggles themselves never invalidate code.
 *
 * <p>{@code $jvmDirect} / {@code $pureRec} / {@code $direct} prologues emit
 * exactly one guarded bounce:
 * {@code if (DapRuntimeGate.isArmedFast() && DapRuntimeGate.shouldBounce(fiber, ccId, info)) return bounceToDebugSlowLoop();}
 * which routes only stepping {@link Fiber}s or trapped closures to the
 * {@link Dispatcher} debug slow loop (INV-STACK-004: bounded accelerators
 * stay droppable per fiber, never process-wide).
 *
 * <p>Per-fiber stepping is marked with {@link #POLL_DEBUG_BIT} in {@link
 * Fiber#pollFlags}, combined with a trapped cost-center / {@link Info}
 * registry. No {@link Fiber} field was added: the bit lives in the existing
 * summary poll word, and trap tables live here (administrative, non-semantic
 * roots per ADR 0019: {@link #untrapAll} releases every entry when the debug
 * episode ends).
 */
public final class DapRuntimeGate {
  private DapRuntimeGate() {}

  /**
   * Debug-step poll bit for {@link Fiber#pollFlags}. Chosen outside the
   * existing {@code POLL_*} mask ({@code 1..16}); the bit is advisory only
   * and never introduces a new async-delivery point (INV-RTS-002): the
   * dispatcher still delivers {@code throwTo} solely at semantic safe points.
   */
  public static final int POLL_DEBUG_BIT = 32;

  /** Entry trap: bounce when a trapped closure is entered. */
  public static final int TRAP_ENTRY = 1;
  /** Force trap: bounce when a trapped thunk is forced. */
  public static final int TRAP_FORCE = 2;

  /** Step kinds (normative DAP mapping, PRD section 4.2). */
  public enum StepKind {
    STEP_IN,
    STEP_OVER,
    STEP_OUT,
    STEP_DEMAND,
    STEP_BACK,
    CONTINUE
  }

  private static boolean startupArmed() {
    try {
      return Boolean.getBoolean("ghcjvm.dap.armed");
    } catch (SecurityException e) {
      return false;
    }
  }

  private static final boolean STARTUP_ARMED = startupArmed();

  private static volatile boolean armed = STARTUP_ARMED;

  /**
   * C2-folded gate (same pattern as {@link CausalJfrTelemetry}): a {@code
   * static final} call site plus its {@code static final} dynamic invoker,
   * initialized to the startup constant.
   */
  private static final MutableCallSite MCS_ARMED =
      new MutableCallSite(MethodHandles.constant(boolean.class, STARTUP_ARMED));

  private static final MethodHandle INVOKER_ARMED = MCS_ARMED.dynamicInvoker();

  /**
   * Hot-loop predicate for the debug-bounce fast path. Reads the {@code
   * MutableCallSite} invoker directly so C2/Graal fold the guard away while
   * the target is the startup constant.
   */
  public static boolean isArmedFast() {
    try {
      return (boolean) INVOKER_ARMED.invokeExact();
    } catch (Throwable t) {
      return armed;
    }
  }

  /** Arm or disarm the gate at runtime (idempotent). */
  public static void setArmed(boolean on) {
    armed = on;
    MCS_ARMED.setTarget(MethodHandles.constant(boolean.class, on));
    MutableCallSite.syncAll(new MutableCallSite[] {MCS_ARMED});
  }

  /** Trapped lexical cost-center ids (see {@link Info#lexicalCostCenterId}). */
  private static final Set<Long> TRAPPED_CC =
      Collections.newSetFromMap(new ConcurrentHashMap<>());

  /**
   * Per-{@link Info} trap flags ({@code TRAP_ENTRY | TRAP_FORCE}). Keyed by
   * descriptor identity; descriptors are static (never guest closures), so
   * the table holds no semantic GC roots over the guest heap. Released by
   * {@link #untrapAll} when the debug episode ends (ADR 0019).
   */
  private static final ConcurrentHashMap<Info, Integer> TRAPPED_INFO =
      new ConcurrentHashMap<>();

  /** Trap {@code ccId}: fibers stepping or entering it bounce. */
  public static void trapCostCenter(long ccId) {
    TRAPPED_CC.add(ccId);
  }

  /** Remove the cost-center trap. */
  public static void untrapCostCenter(long ccId) {
    TRAPPED_CC.remove(ccId);
  }

  /** Trap {@code info} with {@code flags} ({@code TRAP_ENTRY/TRAP_FORCE}). */
  public static void trapInfo(Info info, int flags) {
    if (info != null) {
      TRAPPED_INFO.put(info, flags);
    }
  }

  /** Remove the {@link Info} trap. */
  public static void untrapInfo(Info info) {
    if (info != null) {
      TRAPPED_INFO.remove(info);
    }
  }

  /** Trap flags for {@code info}, or {@code 0} when untrapped. */
  public static int trapFlagsOf(Info info) {
    if (info == null) {
      return 0;
    }
    Integer f = TRAPPED_INFO.get(info);
    return f == null ? 0 : f.intValue();
  }

  /** True when any trap entry is armed (cheap pre-check for tooling). */
  public static boolean hasTraps() {
    return !TRAPPED_CC.isEmpty() || !TRAPPED_INFO.isEmpty();
  }

  /** Release every trap-table entry (end of the debug episode, ADR 0019). */
  public static void untrapAll() {
    TRAPPED_CC.clear();
    TRAPPED_INFO.clear();
  }

  /**
   * Mark {@code f} as stepping: sets {@link #POLL_DEBUG_BIT} in its summary
   * poll word. The dispatcher polls this bit only at existing semantic safe
   * points; it adds no new delivery point.
   */
  public static void markStepping(Fiber f) {
    f.pollFlags |= POLL_DEBUG_BIT;
  }

  /** Clear the stepping mark. */
  public static void clearStepping(Fiber f) {
    f.pollFlags &= ~POLL_DEBUG_BIT;
  }

  /** True when {@code f} carries the stepping mark. */
  public static boolean isStepping(Fiber f) {
    return (f.pollFlags & POLL_DEBUG_BIT) != 0;
  }

  /**
   * Prologue bounce predicate: true only when the gate is armed AND this
   * fiber is stepping or the closure is trapped. Untraced fibers on an
   * armed gate keep the fast path unless they hit a trapped closure.
   */
  public static boolean shouldBounce(Fiber f, long ccId, Info info) {
    if (!isArmedFast()) {
      return false;
    }
    if ((f.pollFlags & POLL_DEBUG_BIT) != 0) {
      return true;
    }
    if (TRAPPED_CC.contains(ccId)) {
      return true;
    }
    return info != null && TRAPPED_INFO.containsKey(info);
  }
}
