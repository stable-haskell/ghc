// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MutableCallSite;
import java.util.Collections;
import java.util.Map;
import java.util.Set;
import java.util.WeakHashMap;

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
 * <p>Per-fiber stepping is marked with the dedicated {@link
 * Fiber#debugStepping} field (P7-3), folded into {@link Fiber#pollFlags}
 * by {@link Fiber} itself; trap tables live here (administrative,
 * non-semantic roots per ADR 0019: {@link #untrapAll} releases every entry
 * when the debug episode ends).
 */
public final class DapRuntimeGate {
  private DapRuntimeGate() {}

  /**
   * Debug-step poll bit (normative value; {@link Fiber#POLL_DEBUG_BIT} is
   * the identical compile-time-constant copy used on the hot recompute
   * path). Chosen outside the existing {@code POLL_*} mask ({@code 1..16});
   * the bit is advisory only and never introduces a new async-delivery
   * point (INV-RTS-002): the dispatcher still delivers {@code throwTo}
   * solely at semantic safe points.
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

  /**
   * Startup-armed constant. The retired launch override is gone (nothing
   * passed it): the gate always starts disarmed and a {@code ghcd --dap}
   * session arms it at runtime via {@link #setArmed}.
   */
  private static final boolean STARTUP_ARMED = false;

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

  /**
   * Arm or disarm the gate at runtime (idempotent, P7-3: synchronized like
   * {@link CausalJfrTelemetry} so concurrent {@code setArmed(true)} /
   * {@code setArmed(false)} cannot desynchronize {@code armed} from the
   * {@code MCS_ARMED} target).
   */
  public static synchronized void setArmed(boolean on) {
    armed = on;
    MCS_ARMED.setTarget(MethodHandles.constant(boolean.class, on));
    MutableCallSite.syncAll(new MutableCallSite[] {MCS_ARMED});
  }

  /** Trapped lexical cost-center ids (see {@link Info#lexicalCostCenterId}). */
  private static final Set<Long> TRAPPED_CC =
      Collections.newSetFromMap(new java.util.concurrent.ConcurrentHashMap<>());

  /**
   * Per-{@link Info} trap flags ({@code TRAP_ENTRY | TRAP_FORCE}). Keyed by
   * descriptor identity; descriptors are static (never guest closures), so
   * the table holds no semantic GC roots over the guest heap. P7-3: a
   * synchronized weak-key table bounded to {@link #MAX_TRAPPED_INFOS}
   * entries, so a long debug episode that traps fresh descriptors can
   * neither leak them unboundedly nor pin them past unlinking. Released
   * wholesale by {@link #untrapAll} when the debug episode ends (ADR 0019).
   */
  private static final int MAX_TRAPPED_INFOS = 4096;

  private static final Map<Info, Integer> TRAPPED_INFO =
      Collections.synchronizedMap(new WeakHashMap<>());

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
    if (info == null) {
      return;
    }
    synchronized (TRAPPED_INFO) {
      if (TRAPPED_INFO.size() >= MAX_TRAPPED_INFOS && !TRAPPED_INFO.containsKey(info)) {
        return;
      }
      TRAPPED_INFO.put(info, flags);
    }
  }

  /** Remove the {@link Info} trap. */
  public static void untrapInfo(Info info) {
    if (info == null) {
      return;
    }
    synchronized (TRAPPED_INFO) {
      TRAPPED_INFO.remove(info);
    }
  }

  /** Trap flags for {@code info}, or {@code 0} when untrapped. */
  public static int trapFlagsOf(Info info) {
    if (info == null) {
      return 0;
    }
    synchronized (TRAPPED_INFO) {
      Integer f = TRAPPED_INFO.get(info);
      return f == null ? 0 : f.intValue();
    }
  }

  /** True when any trap entry is armed (cheap pre-check for tooling). */
  public static boolean hasTraps() {
    synchronized (TRAPPED_INFO) {
      return !TRAPPED_CC.isEmpty() || !TRAPPED_INFO.isEmpty();
    }
  }

  /** Release every trap-table entry (end of the debug episode, ADR 0019). */
  public static void untrapAll() {
    TRAPPED_CC.clear();
    synchronized (TRAPPED_INFO) {
      TRAPPED_INFO.clear();
    }
  }

  /**
   * Mark {@code f} as stepping (P7-3: sets the dedicated {@link
   * Fiber#debugStepping} field and refreshes the summary word — never a raw
   * racy {@code pollFlags |=} that could drop a concurrent foreign inbox
   * post). The dispatcher polls this bit only at existing semantic safe
   * points; it adds no new delivery point.
   */
  public static void markStepping(Fiber f) {
    if (f == null) {
      return;
    }
    f.debugStepping = true;
    f.refreshPollFlags();
  }

  /** Clear the stepping mark. */
  public static void clearStepping(Fiber f) {
    if (f == null) {
      return;
    }
    f.debugStepping = false;
    f.refreshPollFlags();
  }

  /** True when {@code f} carries the stepping mark. */
  public static boolean isStepping(Fiber f) {
    return f != null && f.debugStepping;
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
    if (f != null && f.debugStepping) {
      return true;
    }
    if (TRAPPED_CC.contains(ccId)) {
      return true;
    }
    return info != null && trapFlagsOf(info) != 0;
  }

  /**
   * Debugger trap hook (P7-1: the live {@link Dispatcher} integration
   * point). Invoked by {@link Dispatcher} safe-point drains while the gate
   * is armed and {@link #shouldBounce} fires. The default is null (armed
   * gate, no listener: zero behavior change); a {@code ghcd --dap} session
   * installs a listener to suspend or single-step the bouncing fiber.
   * Volatile publish, lock-free read: the dispatcher calls this on its
   * slow path only.
   */
  public interface DebugTrapHandler {
    /** A safe-point bounce fired for {@code f} at {@code info}. */
    void onDebugTrap(Fiber f, Info info);
  }

  private static volatile DebugTrapHandler trapHandler;

  /** Install (or clear, with null) the debugger trap listener. */
  public static void setTrapHandler(DebugTrapHandler h) {
    trapHandler = h;
  }

  /** The installed trap listener, or null. */
  public static DebugTrapHandler trapHandler() {
    return trapHandler;
  }

  /**
   * P7-1 safe-point poll: called by {@link Dispatcher} safe-point drains.
   * When the gate is disarmed this is one constant-folded check and a
   * return (zero overhead); when armed and the fiber is stepping or the
   * current closure is trapped, the installed {@link DebugTrapHandler}
   * (if any) fires. Never adds an async delivery point: the caller stays
   * at its existing semantic safe point either way (INV-RTS-002).
   */
  public static void onSafePointPoll(Fiber f) {
    if (!isArmedFast() || f == null) {
      return;
    }
    Info at = f.next;
    if (!shouldBounce(f, f.currentCostCenterId, at)) {
      return;
    }
    DebugTrapHandler h = trapHandler;
    if (h != null) {
      h.onDebugTrap(f, at);
    }
  }

  // ------------------------------------------------------------ Slice 4:
  // paused-TSO frame and closure inspection (PRD Part II, Slice 4).
  //
  // Every method below is a pure observer: it never mutates fiber or
  // closure state, never forces a thunk, never installs a blackhole, and
  // never touches the trap tables. While the gate is disarmed each method
  // returns its constant fast-path value after the single constant-folded
  // {@link #isArmedFast} check, without reading a single fiber or closure
  // field (S6: zero overhead off the debug path). All inputs are
  // fail-closed: null fibers, null closures, and unknown ids yield stable
  // sentinel strings or empty lists, never an exception. The rendering
  // vocabulary (mask names, thunk states, CCS paths) is shared with the
  // model {@code Note [Paused TSO inspection]} in {@code GhcdDapEngine}.

  /** Disarmed fast-path sentinel for every inspection string. */
  public static final String INSPECT_DISARMED = "<disarmed>";

  /** Fail-closed sentinel for a null fiber argument. */
  public static final String INSPECT_NO_FIBER = "<no-fiber>";

  /** Mask word rendered with the normative {@link Abi} vocabulary. */
  public static String maskName(int mask) {
    if (mask == Abi.UNMASKED) {
      return "Unmasked";
    }
    if (mask == Abi.MASKED_INTERRUPTIBLE) {
      return "MaskedInterruptible";
    }
    if (mask == Abi.MASKED_UNINTERRUPTIBLE) {
      return "MaskedUninterruptible";
    }
    return "Mask(" + mask + ")";
  }

  /** Thunk state word rendered without touching the payload. */
  static String thunkStateName(int state) {
    if (state == Thunk.UNEVALUATED) {
      return "UNEVALUATED";
    }
    if (state == Thunk.INDIRECTION) {
      return "INDIRECTION";
    }
    return "BLACKHOLE";
  }

  /**
   * One-line TSO snapshot for {@code f}: label, mask, blocker, stack
   * depths, current cost-centre id, thunk-update depth, fuel, and the
   * stepping mark. Disarmed: {@link #INSPECT_DISARMED} with no fiber
   * field read. Never throws.
   */
  public static String tsoStateOf(Fiber f) {
    if (!isArmedFast()) {
      return INSPECT_DISARMED;
    }
    if (f == null) {
      return INSPECT_NO_FIBER;
    }
    try {
      String at = f.next == null ? "<none>" : f.next.toString();
      Object blocked = f.blockedOn;
      return "tso id=" + f.id
          + " at=" + at
          + " mask=" + maskName(f.mask)
          + " blockedOn=" + (blocked == null ? "<none>" : blocked.getClass().getSimpleName())
          + " depthW=" + f.stackDepthWords()
          + " depthR=" + f.stackDepthRefs()
          + " cc=" + f.currentCostCenterId
          + " stepping=" + f.debugStepping;
    } catch (RuntimeException e) {
      return "<tso-unreadable>";
    }
  }

  /**
   * Cost-centre and evaluation trace for {@code f}: the lexical
   * cost-centre id of the current closure, the live {@link
   * CostCentreStack} path, and the active thunk-update depth.
   * Disarmed: {@link #INSPECT_DISARMED}. Never throws.
   */
  public static String costCentreTraceOf(Fiber f) {
    if (!isArmedFast()) {
      return INSPECT_DISARMED;
    }
    if (f == null) {
      return INSPECT_NO_FIBER;
    }
    try {
      long cc = f.next == null ? f.currentCostCenterId : f.next.lexicalCostCenterId;
      return "cc id=" + cc
          + " path=" + CostCentreStack.currentOf(f)
          + " thunkUpdateDepth=" + f.activeThunkUpdateDepth;
    } catch (RuntimeException e) {
      return "<cc-unreadable>";
    }
  }

  /**
   * Evaluation trace for {@code f}: remaining fuel, thunk-update depth,
   * and the stepping mark. Disarmed: {@link #INSPECT_DISARMED}. Never
   * throws.
   */
  public static String evalTraceOf(Fiber f) {
    if (!isArmedFast()) {
      return INSPECT_DISARMED;
    }
    if (f == null) {
      return INSPECT_NO_FIBER;
    }
    try {
      return "eval fuel=" + f.fuel
          + " thunkUpdateDepth=" + f.activeThunkUpdateDepth
          + " stepping=" + f.debugStepping;
    } catch (RuntimeException e) {
      return "<eval-unreadable>";
    }
  }

  /**
   * Peek-without-forcing closure description (model {@code peekHeap}).
   * Thunks render their state and blackhole owner, constructors their
   * tag; nothing is forced and no blackhole is installed. Disarmed:
   * {@link #INSPECT_DISARMED}. Never throws.
   */
  public static String closureDescribe(Object closure) {
    if (!isArmedFast()) {
      return INSPECT_DISARMED;
    }
    if (closure == null) {
      return "<unknown var null>";
    }
    try {
      if (closure instanceof Thunk t) {
        int state = t.stateAcquire();
        if (state == Thunk.INDIRECTION) {
          return "<indirection>";
        }
        Object owner = t.blackholeOwner();
        if (owner instanceof Fiber of) {
          return "<blackholed by paused Fiber #" + of.id + ">";
        }
        if (owner != null) {
          return "<blackholed by running fiber>";
        }
        String name;
        try {
          name = t.getClass().getSimpleName();
        } catch (RuntimeException e) {
          name = "thunk";
        }
        return "<thunk: " + name + " state=" + thunkStateName(state) + ">";
      }
      if (closure instanceof Con c) {
        return "<con tag=" + c.tag() + ">";
      }
      return "<value " + closure.getClass().getSimpleName() + ">";
    } catch (RuntimeException e) {
      return "<closure-unreadable>";
    }
  }

  /**
   * Multi-fiber paused-TSO table: one {@link #tsoStateOf} line per fiber,
   * sorted by fiber id for determinism. The input is never retained
   * (administrative snapshot, ADR 0019). Disarmed (or null input): the shared
   * immutable empty list (no per-call allocation). Never
   * throws; null entries and unreadable fibers contribute sentinels.
   */
  public static java.util.List<String> pausedTsoTable(Iterable<Fiber> fibers) {
    // Disarmed fast path (See Note [B3 Compact Cont Inline Budget] in {@link HsHandle}): the
    // overwhelmingly common DAP-off call used to allocate an ArrayList before checking the
    // gate. The shared immutable empty list removes that per-call allocation; the armed path
    // below still returns a mutable snapshot list as before.
    if (!isArmedFast() || fibers == null) {
      return java.util.List.of();
    }
    java.util.List<String> rows = new java.util.ArrayList<>();
    try {
      java.util.List<Fiber> sorted = new java.util.ArrayList<>();
      for (Fiber f : fibers) {
        sorted.add(f);
      }
      sorted.sort((a, b) -> {
        int ai = a == null ? Integer.MAX_VALUE : a.id;
        int bi = b == null ? Integer.MAX_VALUE : b.id;
        return Integer.compare(ai, bi);
      });
      for (Fiber f : sorted) {
        rows.add(tsoStateOf(f));
      }
    } catch (RuntimeException e) {
      rows.add("<tso-table-unreadable>");
    }
    return rows;
  }
}
