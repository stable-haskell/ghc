// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.lang.reflect.Method;
import java.lang.reflect.Modifier;
import java.util.concurrent.ConcurrentHashMap;

/**
 * W24: runtime gates for {@code $jvmDirect} depth-bounded structured
 * recursion over strict/WHNF ADTs, {@link ByteArray}, and {@link HsArray}.
 *
 * <p>A {@code $jvmDirect} worker ({@code b<N>$jvmDirect(Fiber f, <typed
 * long/double/Object args...>, int depth)}) runs recursive tree/list
 * traversals directly on the Java stack with typed field extraction and no
 * {@link Fiber#pushInfo} traffic, while preserving 100% of
 * INV-STACK-001..005, INV-RTS-001..004, and INV-HEAP-001..005:
 *
 * <ul>
 *   <li>Bounded Java nesting: every recursive call passes {@code depth - 1}
 *   and bails out at {@code depth <= 0}; self-tail calls loop in constant
 *   Java stack with periodic {@code PURE_QUANTUM} fuel/async polls that
 *   consume no depth. {@link StackOverflowError} never implements Haskell
 *   stack overflow (INV-STACK-004/005).</li>
 *   <li>Zero observable side effects before commit: only allocation/pure
 *   traversal runs inside speculation, and entry is gated off while
 *   allocation limits are armed ({@link AllocationCounterOps#isLimitEnabled}),
 *   so an abort that re-enters the normal {@code $direct}/continuation
 *   machine re-executes from the function entry arguments with identical
 *   Haskell semantics. Charges inside the worker run through {@link
 *   AllocationCharge#chargeAfterSuccess} (which honors
 *   {@code SP_SINGLE_FIBER_UNBOUNDED}), so committed paths account exactly;
 *   aborted paths are re-charged identically by the eager re-execution.</li>
 *   <li>Thunk discipline (INV-RTS-002/004): every scrutinized {@code CaseE}
 *   target and every projected reference field is peeked with {@link
 *   Thunk#unwrapWhnf}; a {@code null} peek (unevaluated {@link Thunk})
 *   bails out at once, and the RTS {@code UpdateFrame} machine forces the
 *   thunk on the eager re-execution.</li>
 *   <li>O(1) abort / linear deep completion: the abort block sets {@link
 *   Fiber#jvmDirectAbort} and {@link Fiber#jvmDirectCooldown}; every entry
 *   bridge checks {@link #shouldEnter} (decrement-and-skip) before paying
 *   for a worker call, so a tree deeper than {@code MAX_JVM_DIRECT_DEPTH}
 *   costs one bounded speculation plus one linear eager traversal, never
 *   exponential retry. Transient scheduler preemption uses a separate
 *   yield block ({@link #abortYield}, zero cooldown), so a timer tick
 *   never decays into a self-resetting cooldown lockout.</li>
 * </ul>
 *
 * <p>Kill switches (read dynamically so harnesses can A/B both modes in one
 * JVM where noted):
 * <ul>
 *   <li>{@code -Dghcjvm.codegen.jvmDirect=false} disables all speculation
 *   (compiler stops emitting workers; the runtime gates additionally
 *   refuse entry). Default {@code true}.</li>
 *   <li>{@code -Dghcjvm.codegen.jvmDirectMaxDepth=64} bounds one
 *   speculation's Java-frame nesting. Read fresh on every worker entry so
 *   tests can shrink it without recompiling.</li>
 * </ul>
 */
public final class JvmDirectSupport {
  private JvmDirectSupport() {}

  /** W24: global toggle property; speculation is enabled by default. */
  public static final String JVM_DIRECT_PROPERTY = "ghcjvm.codegen.jvmDirect";

  /** W24: per-speculation Java-frame bound property (default 64). */
  public static final String JVM_DIRECT_MAX_DEPTH_PROPERTY = "ghcjvm.codegen.jvmDirectMaxDepth";

  /**
   * W24 / Wave 33Q: default bound on one {@code $jvmDirect} speculation's
   * Java-frame nesting. Non-tail and mutual-tail calls pass {@code depth - 1}
   * and bail at zero, so the worker's own frames stay bounded (&lt;64 KB on a
   * 1 MB carrier stack) while covering 512..1024-bit modular exponentiation
   * ({@code primetest}/{@code rsa} ~500..800 steps) in a single commit.
   */
  public static final int MAX_JVM_DIRECT_DEPTH = 1024;

  /**
   * W24: steps between fuel/async/capability polls on a self-tail loop
   * inside a {@code $jvmDirect} worker. Mirrors {@code $pureRec}'s quantum
   * so a divergent loop still polls async delivery promptly while the
   * unbounded single-fiber fast path holds the per-backedge cost at zero
   * (the compiler emits the countdown only where the fast path has
   * fallen; see the worker prologue notes).
   */
  public static final int JVM_DIRECT_QUANTUM = 4096;

  /**
   * W24: total replenished steps per root speculation. A divergent
   * worker still diverges, but only after bounded speculation; the abort
   * runs the eager path which diverges exactly.
   */
  public static final int JVM_DIRECT_MAX_STEPS = 1 << 26;

  /**
   * W24: minimum {@code f.fuel} for entering a {@code $jvmDirect} worker
   * at a bridge. A nearly-drained fiber is due a dispatcher turn, so the
   * bridge takes the eager path instead of speculating.
   */
  public static final int JVM_DIRECT_MIN_FUEL = 64;

  /**
   * W24: entry bridges skip speculation while positive (decrementing on
   * each skip); the abort block installs this value. Bounds the retry
   * storm on trees deeper than the max depth to one bounded speculation
   * per cooldown window plus the linear eager traversal.
   */
  public static final int ABORT_COOLDOWN = 64;

  /**
   * W24: consecutive thunk-peek aborts tolerated before arming the
   * anti-retry cooldown. A 1-step lazy free-var force (tail-sum's
   * {@code nn}/{@code s}, nqueens' {@code cols} spine) settles after one
   * eager pass, so the next speculation commits and resets the streak;
   * only 8 straight thunk bailouts with no intervening commit or
   * quantum refill (a genuinely lazy infinite stream) arm the cooldown,
   * preserving O(1) amortized cost.
   */
  public static final int THUNK_STREAK_LIMIT = 8;

  /**
   * Fast-runtime zero-lookup flags (JFR wave 28: {@code enabled()} /
   * {@code maxDepth()} parsed {@code System.getProperty} on every
   * {@code $jvmDirect} entry). Under {@code FAST_RUNTIME} (packaged and
   * benchmark JARs) the defaults are frozen into {@code static final}
   * constants so the hot path pays zero property lookups; an explicit
   * {@code -D...=false} (or a custom max-depth) still disables the fast
   * path and falls through to the dynamic read, so unit-test harnesses
   * ({@code FAST_RUNTIME == false}) and kill switches behave exactly as
   * before.
   *
   * <p>Wave 29AY: {@code ghcjvm.allowUserFfi} is an FFI capability gate
   * ONLY, never a slow/debug-runtime toggle and never consulted here.
   * The fast runtime engages whenever {@code -Dghcjvm.fastRuntime} is
   * unset-but-profiled or {@code "true"} and disengages on an explicit
   * {@code -Dghcjvm.fastRuntime=false}; a both-unset JVM (plain dev/test
   * launch with no profile flags) keeps the legacy slow default, so the
   * dynamic per-call {@link #maxDepth()} lookup and its {@code "64"}
   * default keep working exactly as before there. Under {@code --profile
   * pure} ({@code -Dghcjvm.allowUserFfi=false} passed explicitly, no
   * fastRuntime flag) speculation stays enabled and {@link #maxDepth()}
   * stays frozen at {@link #FAST_DEFAULT_MAX_DEPTH} instead of dropping to
   * the slow per-call lookup (same 64-step default either way).
   */
  private static final boolean FAST_RUNTIME = isFastRuntimeDefault();

  /** Wave 29AY: frozen decoupled default (same rule as the live gates). */
  private static boolean isFastRuntimeDefault() {
    String fastRuntime = System.getProperty("ghcjvm.fastRuntime");
    if (fastRuntime != null) {
      return !"false".equalsIgnoreCase(fastRuntime);
    }
    return System.getProperty("ghcjvm.allowUserFfi") != null;
  }

  /**
   * Wave 29BB: default per-speculation bound applied while {@link #FAST_RUNTIME}
   * holds and no explicit {@code -Dghcjvm.codegen.jvmDirectMaxDepth=...} is set.
   * Kept at the cooperative 64-step quantum (the same default the slow per-call
   * lookup in {@link #maxDepth()} applies), so tight single-fiber loops keep
   * their 64-step scheduler responsiveness (INV-STACK-004) while the inline
   * RTS fast paths stay enabled under {@code --profile pure}. An explicit
   * property (including a larger bound for deep-recursion workloads) still
   * disables the freeze and takes the dynamic path bit-for-bit as before.
   */
  public static final int FAST_DEFAULT_MAX_DEPTH = 64;

  private static final boolean FAST_JVM_DIRECT_ON = FAST_RUNTIME
      && Boolean.parseBoolean(System.getProperty(JVM_DIRECT_PROPERTY, "true"));
  private static final int FAST_MAX_DEPTH = (FAST_RUNTIME
      && System.getProperty(JVM_DIRECT_MAX_DEPTH_PROPERTY) == null)
      ? FAST_DEFAULT_MAX_DEPTH : -1;

  /** Whether {@code $jvmDirect} speculation is enabled (default true). */
  public static boolean enabled() {
    return FAST_JVM_DIRECT_ON
        || Boolean.parseBoolean(System.getProperty(JVM_DIRECT_PROPERTY, "true"));
  }

  /**
   * Current per-speculation depth bound. Parses {@code
   * -Dghcjvm.codegen.jvmDirectMaxDepth} on every call (clamped to at
   * least 1) so tests can shrink the bound without recompiling; falls
   * back to 64 when unset and to {@link #MAX_JVM_DIRECT_DEPTH} when malformed.
   * While {@link #FAST_RUNTIME} holds with no explicit property, the bound is
   * frozen at {@link #FAST_DEFAULT_MAX_DEPTH} (the same 64) with zero lookup.
   */
  public static int maxDepth() {
    if (FAST_MAX_DEPTH > 0) {
      return FAST_MAX_DEPTH;
    }
    try {
      int d = Integer.parseInt(System.getProperty(JVM_DIRECT_MAX_DEPTH_PROPERTY, "64"));
      return Math.max(1, d);
    } catch (NumberFormatException e) {
      return MAX_JVM_DIRECT_DEPTH;
    }
  }

  /**
   * W24: whether fiber {@code f} may enter a {@code $jvmDirect} worker.
   * Refuses when the global toggle is off, the anti-retry cooldown is
   * armed, the fiber is in Wave14 checking/frame-counting mode, an
   * allocation limit is armed, async/yield work is pending ({@code
   * pollFlags != 0}), or a stack-clone capture is live. Every refusal
   * takes the normal explicit-stack path, so semantics stay exact.
   */
  public static boolean shouldEnter(Fiber f) {
    if (f == null || !enabled()) {
      return false;
    }
    if (f.jvmDirectCooldown > 0) {
      f.jvmDirectCooldown--;
      return false;
    }
    if (f.checking) {
      return false;
    }
    if (AllocationCounterOps.isLimitEnabled(f)) {
      return false;
    }
    if (f.pollFlags != 0) {
      return false;
    }
    return true;
  }

  /**
   * W24: pre-recursion gate. Returns true when the worker must bail out:
   * {@code depth <= 0}, pending async/yield work, or fiber-fuel expiry
   * outside the single-fiber unbounded fast path (which consumes one fuel
   * unit per check). While the fast path holds, fuel is untouched, so
   * single-fiber batch runs keep the per-call cost at zero instructions
   * past the depth compare.
   */
  public static boolean mustBail(Fiber f, int depth) {
    if (depth <= 0) {
      return true;
    }
    if (f.pollFlags != 0) {
      return true;
    }
    if (!RtsSwitchPoints.isSingleFiberUnboundedFast() && --f.fuel <= 0) {
      return true;
    }
    return false;
  }

  /**
   * W34I: single-fiber unbounded probe for {@code $pureRec} workers.
   * Generated code cannot name {@link RtsSwitchPoints} (it is deliberately
   * absent from the {@code Loader} allowlist), so workers gate through this
   * already-allowlisted owner instead. While valid, HotSpot C2 folds the
   * underlying {@code SwitchPoint} guard to zero instructions.
   */
  public static boolean isSingleFiberUnbounded() {
    return RtsSwitchPoints.isSingleFiberUnboundedFast();
  }

  /**
   * W34I: elision gate for the {@code $pureRec} fuel quantum. Returns true
   * exactly when {@code f} is a scheduled program fiber running under the
   * single-fiber unbounded speculation, in which case the worker skips the
   * whole per-head {@code f.fuel} decrement plus the quantum refill: no
   * heap load/store traffic on the hot path and no 4,096-step abort on the
   * permanent birth {@code yieldToScheduler} flag. Standalone harness
   * fibers ({@code new Fiber(...)} is never scheduled) always return false,
   * so every existing unit test keeps bit-identical fuel accounting and
   * abort behavior regardless of guard state or test order. A scheduled
   * fiber observed after the guard has fallen (genuine multi-fiber, timer,
   * or async-active scheduling) also returns false and takes the legacy
   * quantum with its abort gates intact.
   */
  public static boolean skipPureRecFuel(Fiber f) {
    return f.scheduled && !f.checking && RtsSwitchPoints.isSingleFiberUnboundedFast();
  }

  /**
   * Abort a speculative word-only computation before its next quantum.
   * A scheduled single fiber carries a permanent yield flag from birth.
   * Honor that flag once the single-fiber guard falls. A standalone
   * fiber always uses an explicit yield request. Neither case changes
   * fuel or the step count accumulated by the generated worker.
   */
  public static boolean pureRecMustBail(Fiber f) {
    return f.checking || f.deliveringAsync || f.debugStepping
        || f.pollFlags != 0 || f.raised != null || AllocationCounterOps.isLimitEnabled(f)
        || (f.yieldToScheduler && (!f.scheduled || !RtsSwitchPoints.isSingleFiberUnbounded()));
  }

  /**
   * W34I: outlined {@code $pureRec} cold step-budget refill. The worker
   * keeps the four abort-gate polls and the additive {@code f.fuel}
   * refill inline (Wave 31 / Wave 34E pin the inline shape: single-load
   * {@code dup2_x1} decrement, additive {@code ladd} refill, all four
   * {@code Fiber} gate polls in the worker method); this helper owns the
   * step-counter accumulation plus the {@code maxSteps} bound so the cold
   * region shrinks to one static call. Returns true when the worker must
   * abort to the shared abort block (which runs the explicit-stack
   * fallback exactly), false to continue.
   *
   * <p>The gate rechecks narrow the poll-to-commit race: the worker polls
   * the transient gates just before the call, and a concurrent async
   * delivery, limit arming, or scheduler kick landing in between still
   * aborts outward instead of committing steps past it. The {@code
   * yieldToScheduler} recheck uses scheduled-fiber fix semantics (the W24
   * {@code quantumSlowPath} rule): a pending yield aborts only for a
   * standalone harness fiber (which arms it explicitly to simulate
   * preemption) or for a scheduled fiber observed after the single-fiber
   * unbounded guard has fallen. A scheduled fiber's permanent birth flag
   * alone never aborts here; the production fast path additionally skips
   * the whole quantum via {@link #skipPureRecFuel}.
   *
   * @param f the running fiber (already gate-polled by the worker)
   * @param flag the worker's abort/step cell; {@code flag[1]} accumulates
   *     one {@code quantum} per refill
   * @param quantum steps credited per refill ({@code PURE_QUANTUM})
   * @param maxSteps total-step bound ({@code PURE_MAX_STEPS})
   * @return true when the worker must abort, false to continue
   */
  public static boolean refillPureRecFuel(Fiber f, int[] flag, int quantum, int maxSteps) {
    if (f.checking || f.deliveringAsync || AllocationCounterOps.isLimitEnabled(f)) {
      return true;
    }
    if (f.yieldToScheduler && (!f.scheduled || !RtsSwitchPoints.isSingleFiberUnbounded())) {
      return true;
    }
    int next = flag[1] + quantum;
    flag[1] = next;
    return next > maxSteps;
  }

  /**
   * W24b: cold fuel-replenish path for {@code $jvmDirect} workers,
   * outlined so the hot loop keeps only the countdown and the quantum
   * boundary branch. Refills {@code f.fuel} to {@link
   * #JVM_DIRECT_QUANTUM}, accumulates one quantum into the worker's step
   * counter, and bounds total speculation at {@link
   * #JVM_DIRECT_MAX_STEPS}. Returns the updated step count, {@code -1}
   * (never a valid count) on a transient scheduler/mode refusal, or
   * {@code -2} (never a valid count) on total-step exhaustion.
   * Transient refusals (checking or frame-counting mode, a delivering
   * async exception, or an armed allocation limit) are normal
   * scheduling, not failed speculation: the abort flag is set with zero
   * cooldown via {@link #abortYield} so the next bridge call re-enters
   * at once. A pending {@code yieldToScheduler} alone is NOT a
   * transient refusal: every scheduled program fiber carries {@code
   * yieldToScheduler == true} permanently at birth (it only tells
   * {@code Dispatcher.run} to return {@code Abi.YIELD} instead of
   * looping), so treating it as preemption aborted every real program
   * at 4,096 steps and never refilled. Only a genuine multi-fiber /
   * timer-attached / async-active round-robin expiry ({@code
   * yieldToScheduler} while {@link RtsSwitchPoints#isSingleFiberUnbounded}
   * has fallen) honors the 4,096-step quantum: it aborts with the
   * anti-retry cooldown via {@link #abort} so a long loop runs the
   * explicit-stack fallback instead of re-speculating 4,096 wasted
   * steps per eager step. Total-step exhaustion likewise arms the
   * cooldown. The entry bridge runs the explicit-stack fallback exactly
   * on every negative path.
   */
  public static long quantumSlowPath(Fiber f, long steps) {
    if (f.checking || f.deliveringAsync || AllocationCounterOps.isLimitEnabled(f)) {
      abortYield(f);
      return -1;
    }
    if (f.yieldToScheduler && !RtsSwitchPoints.isSingleFiberUnbounded()) {
      // Genuine multi-fiber / timer-attached / async-active scheduler:
      // honor the 4,096-step round-robin quantum and arm the cooldown so
      // long loops (> 4,096 steps) don't re-speculate and waste 4,096
      // steps on every single eager step.
      abort(f);
      return -2;
    }
    f.fuel = JVM_DIRECT_QUANTUM;
    long next = steps + JVM_DIRECT_QUANTUM;
    if (next > JVM_DIRECT_MAX_STEPS) {
      abort(f);
      return -2;
    }
    f.jvmDirectThunkStreak = 0;
    return next;
  }

  /**
   * W24: single-acquire WHNF peek over any value. A {@link Con} (or any
   * non-thunk) rides through; an evaluated {@link Thunk} resolves to its
   * payload; an unevaluated thunk yields {@code null} and the caller bails
   * out (the eager re-execution forces it through the RTS update
   * machine; INV-RTS-002/004).
   */
  public static Object peekWhnf(Object c) {
    return Thunk.unwrapWhnf(c);
  }

  /**
   * W24: true when {@code c} is already WHNF (a {@link Con} or any
   * non-thunk value, or an evaluated thunk). False exactly when {@code c}
   * is an unevaluated {@link Thunk} that speculation must not touch.
   */
  public static boolean isWhnf(Object c) {
    if (!(c instanceof Thunk)) {
      return true;
    }
    return ((Thunk) c).unwrapWhnfOrNull() != null;
  }

  /**
   * W24: record a worker bailout on {@code f}: sets the abort flag the
   * entry bridge observes and arms the anti-retry cooldown. The bridge
   * clears the flag and runs the normal explicit-stack path. Reserved
   * strictly for failed speculation: depth exhaustion, total-step
   * exhaustion, and the 8-strike thunk-peek arming inside {@link
   * #abortThunkPeek} (deep trees stay O(1): one bounded speculation
   * plus one linear eager traversal, never exponential retry).
   * Transient scheduler conditions (pending async/yield work, drained
   * fuel, checking mode, armed allocation limits) are normal
   * scheduling, not failed speculation: they use {@link #abortYield},
   * which sets the flag with zero cooldown so the next bridge call
   * re-enters speculation at once instead of decaying into a
   * self-resetting cooldown lockout.
   */
  public static void abort(Fiber f) {
    f.jvmDirectAbort = true;
    f.jvmDirectCooldown = ABORT_COOLDOWN;
  }

  /**
   * W24: record a transient scheduler bailout on {@code f}: sets the
   * abort flag the entry bridge observes with zero cooldown. The
   * bridge clears the flag and runs the normal explicit-stack path.
   * Used for cooperative preemption ({@code pollFlags != 0}),
   * checking/frame-counting mode, delivering async exceptions, and
   * armed allocation limits. None of these is failed speculation, so no
   * anti-retry cooldown is armed: the very next bridge call may
   * speculate again. Drained fuel quanta and a bare {@code
   * yieldToScheduler} no longer take this path: the former refills while
   * the single-fiber unbounded guard holds, and the latter alone (the
   * permanent state of every scheduled program fiber) never preempts;
   * only genuine multi-fiber round-robin expiry arms the cooldown via
   * {@link #abort}.
   */
  public static void abortYield(Fiber f) {
    f.jvmDirectAbort = true;
  }

  /**
   * W24: record a thunk-peek bailout on {@code f}: sets the abort flag
   * the entry bridge observes but leaves the anti-retry cooldown alone
   * until {@link #THUNK_STREAK_LIMIT} consecutive thunk-peek aborts
   * occur with no intervening {@code $jvmDirect} commit or quantum
   * refill. A 1-step lazy free-var force therefore re-enters on the
   * very next call (the eager pass settles the thunk, the next
   * speculation commits and resets the streak), while a genuinely
   * lazy infinite stream still arms the cooldown after 8 straight
   * bailouts, preserving O(1) amortized cost.
   */
  public static void abortThunkPeek(Fiber f) {
    f.jvmDirectAbort = true;
    if (++f.jvmDirectThunkStreak >= THUNK_STREAK_LIMIT) {
      f.jvmDirectCooldown = ABORT_COOLDOWN;
      f.jvmDirectThunkStreak = 0;
    }
  }

  /**
   * W24: charge a committed constructor allocation. Thin wrapper over
   * {@link AllocationCharge#chargeAfterSuccess}, which honors
   * {@code SP_SINGLE_FIBER_UNBOUNDED} (zero-fence plain accumulation
   * while the guard holds, exact atomic accounting otherwise).
   */
  public static void chargeAlloc(Fiber f, long bytes) {
    AllocationCharge.chargeAfterSuccess(f, bytes);
  }

  // ---------------------------------------------------------- Wave 31 HO devirt

  /**
   * Wave 31: runtime profile-guided higher-order devirtualization inside
   * {@code $jvmDirect} (graduate, committed on).
   *
   * @return whether higher-order devirtualization inside {@code $jvmDirect} is enabled
   */
  public static boolean hoDevirtEnabled() {
    return true;
  }

  /**
   * Wave 31: opaque resolved higher-order target. Guest (generated) code
   * only ever observes this as {@link Object} (no checkcast, no interface
   * dispatch — the Loader allowlist admits the owning {@code
   * JvmDirectSupport} class, never this nested type); the static {@code
   * hoCall*} helpers below cast internally and invoke the bound handle.
   *
   * <p>Each resolution builds a FRESH target: the handle is the callee's
   * {@code b<N>$jvmDirect} worker with the receiver and this resolution's
   * {@link Pap} prefix captures bound, so the call shape is always exactly
   * {@code (Fiber, args..., int) -> result} with concrete {@code long} /
   * {@code Object} lanes. Two Paps over the same worker with different
   * captures (e.g. sections {@code (+# 1#)} and {@code (+# 2#)}) therefore
   * never alias. Targets are short-lived (a worker-frame local or an
   * inline temporary): no raw Haskell closure root ever rests in a static
   * map (INV-HEAP-002/005). HotSpot C2 profiles this monomorphic
   * final-field handle per call site ({@code TypeProfileWidth = 2}) and
   * speculatively inlines the concrete worker into the caller loop — no
   * {@code jmp *(%rbx)}-style indirect branch on the hot path.
   */
  public static final class HoTarget {
    final MethodHandle mh;
    final boolean wordResult;
    final long capW0;
    final long capW1;
    final Object capR0;
    final Object capR1;

    HoTarget(MethodHandle mh, boolean wordResult) {
      this(mh, wordResult, 0L, 0L, null, null);
    }

    HoTarget(MethodHandle mh, boolean wordResult,
        long capW0, long capW1, Object capR0, Object capR1) {
      this.mh = mh;
      this.wordResult = wordResult;
      this.capW0 = capW0;
      this.capW1 = capW1;
      this.capR0 = capR0;
      this.capR1 = capR1;
    }
  }

  /**
   * Cache key: worker method name and exact {@link MethodType} (w290).
   * Keying on the {@code MethodType} itself (structural equality) drops
   * the per-resolve descriptor-string rendering that the former string
   * key paid on every higher-order call.
   */
  private record HoKey(String name, MethodType type) {}

  /**
   * Bounded {@link MethodType} shape cache (w290): the former
   * {@code hoMethodType} allocated a fresh {@code Class<?>[]} parameter
   * array plus a {@code MethodType} on every {@code resolveHo}, cache hit
   * or miss. Helper-backed shapes are tiny (at most two captures, one or
   * two call lanes per side), so the packed shape key below admits only
   * shapes with every count in {@code [0,255]} and at most two capture
   * reps; anything wider bypasses the cache and computes directly.
   * Admission stops at {@link #HO_METHOD_TYPE_LIMIT} shapes so a hostile
   * shape stream cannot grow the table without bound. Values are pure
   * type shapes (no guest roots, INV-HEAP-005).
   */
  private static final int HO_METHOD_TYPE_LIMIT = 256;

  private static final ConcurrentHashMap<Long, MethodType> HO_METHOD_TYPES =
      new ConcurrentHashMap<>();

  /** One class's resolved workers: capture-free handle or miss marker. */
  private record HoEntry(MethodHandle mh, boolean miss) {
    static HoEntry hit(MethodHandle mh) {
      return new HoEntry(mh, false);
    }

    static HoEntry missed() {
      return new HoEntry(null, true);
    }
  }

  /**
   * Per-class resolve tables. A {@link ClassValue} drops the whole table
   * when the guest class unloads, so neither the capture-free handles, the
   * miss markers, nor the guest classes leak in the long-lived {@code
   * ghcd} daemon (and no static map ever holds a raw Haskell closure root
   * or a guest {@code ClassLoader}).
   */
  private static final class HoTables
      extends ClassValue<ConcurrentHashMap<HoKey, HoEntry>> {
    @Override
    protected ConcurrentHashMap<HoKey, HoEntry> computeValue(Class<?> type) {
      return new ConcurrentHashMap<>();
    }
  }

  private static final HoTables HO_TABLES = new HoTables();

  /**
   * Cold gate block of {@link #resolveHo} (See Note [B3 Direct-Worker Name
   * Outlining]): unwraps the WHNF value and checks the callee identity and
   * prefix-capture shape. Returns the resolvable Pap, or null to miss
   * exactly as the inline gates did.
   */
  private static Pap hoResolvablePap(Object f) {
    // Committed on (Wave 31 graduate): the runtime always resolves.
    if (f == null) {
      return null;
    }
    Object w = Thunk.unwrapWhnf(f);
    if (w == null) {
      return null;
    }
    if (!(w instanceof Pap pap)) {
      return null;
    }
    Info fun = pap.fun;
    if (fun == null || fun.code == null || fun.kind != Abi.FUNCTION) {
      return null;
    }
    // M6: explicit capture counts (no exception-driven probing loop, so a
    // Pap shape that answers out-of-range reads with a default can never
    // spin forever).
    int words = pap.wordCount();
    int refs = pap.refCount();
    if (words < 0 || refs < 0 || words + refs > 2) {
      return null;
    }
    return pap;
  }

  /**
   * Cold shape gate of {@link #resolveHo} (See Note [B3 Direct-Worker Name
   * Outlining]): the M3 full-arity saturation check, the total-shape range
   * check, and the W28F remaining-shape check. True exactly when the
   * inline gates passed.
   */
  private static boolean hoShapeOk(
      Info fun, int words, int refs, int nWords, int nRefs, boolean wordResult) {
    // M3: the call must saturate the callee's FULL STG arity (captures plus
    // call arguments equal every formal, counting erased void formals),
    // and the callee must have no erased void (State#) formals at all. A
    // partial application such as {@code f mba} over {@code
    // MutableByteArray# -> State# -> ...} (formalArity 2, one argument
    // here) misses and bounces, returning the PAP/function exactly as STG
    // demands instead of running the effect early. (formalArity counts
    // every post-unarise formal including voids; wordArgs+refArgs count
    // only real lanes, so their equality is exactly "no void formals".)
    int totalFormals = words + refs + nWords + nRefs;
    if (totalFormals != fun.formalArity
        || fun.formalArity != fun.wordArgs + fun.refArgs) {
      return false;
    }
    int totalWords = words + nWords;
    int totalRefs = refs + nRefs;
    if (totalWords + totalRefs < 1 || totalWords + totalRefs > 4) {
      return false;
    }
    // W28F: the REMAINING call shape (after prefix captures) must be
    // helper-backed (single/double word/ref lanes over the matching result
    // lane); the total worker type may be mixed (e.g. W1R1 captures plus a
    // word call arg). Any other remaining mix misses, so the caller takes
    // the shared explicit-stack fallback with exact semantics instead of
    // failing a reflective invocation.
    if (wordResult
        ? !(nRefs == 0 && (nWords == 1 || nWords == 2))
        : !(nWords == 0 && (nRefs == 1 || nRefs == 2))) {
      return false;
    }
    return true;
  }

  /**
   * Wave 31: resolve a dynamic closure value to its {@code $jvmDirect}
   * worker, or return {@code null} when the call must bounce to the
   * explicit stack. Resolution is strict and fail-closed:
   *
   * <ul>
   *   <li>An unevaluated {@link Thunk} (or a black hole) peeks to {@code
   *   null}: the caller bounces immediately rather than forcing on the
   *   Java stack (INV-RTS-002).</li>
   *   <li>Only {@link Pap} values resolve (function values are {@link
   *   Pap.C0} via {@link Pap#ofFunction}; under-saturated applications
   *   carry their prefix captures, which fill the callee's leading
   *   formals). A bare {@link Code} value carries no entry label and never
   *   resolves.</li>
   *   <li>At most two prefix captures are supported (zero-capture top-level
   *   functions and dictionary methods, single-capture sections, and
   *   two-capture PAPs such as {@code f a b} with arity 3: {@link Pap.W2},
   *   {@link Pap.R2}, {@link Pap.W1R1} plus general {@link Pap} shapes with
   *   {@code capturedWords + capturedRefs <= 2}); wider prefixes refuse.</li>
   *   <li>Only helper-backed remaining-call shapes resolve ({@code (W)/(WW)
   *   -> long}, {@code (R)/(RR) -> Object}, matching {@link #hoCallW}, {@link
   *   #hoCallWW}, {@link #hoCallR}, and {@link #hoCallRR}); the total worker
   *   type stays lane-exact ({@code (Fiber, longs..., Objects..., int)} with
   *   captures preceding call arguments. Any other remaining mix misses, so
   *   the caller bounces instead of failing an invocation.</li>
   *   <li>The worker is located by exact name ({@code "b" + fun.label +
   *   "$jvmDirect"}) on the runtime class of {@code fun.code}, and its
   *   type must equal the expected lane-exact {@link MethodType}; overload
   *   ambiguity is impossible (name-exact) and a non-{@code $jvmDirect}
   *   callee simply misses.</li>
   * </ul>
   *
   * @param f the closure value (already a local, never forced here)
   * @param nWords number of trailing word-lane call arguments
   * @param nRefs number of trailing reference-lane call arguments
   * @param wordResult true for a {@code long} result, false for {@code Object}
   * @return the bound target, or {@code null} to bounce
   */
  public static Object resolveHo(Object f, int nWords, int nRefs, boolean wordResult) {
    Pap pap = hoResolvablePap(f);
    if (pap == null) {
      return null;
    }
    Info fun = pap.fun;
    int words = pap.wordCount();
    int refs = pap.refCount();
    if (!hoShapeOk(fun, words, refs, nWords, nRefs, wordResult)) {
      return null;
    }
    byte[] capReps = pap.argReps();
    MethodType mt = hoMethodType(capReps, words, refs, nWords, nRefs, wordResult);
    if (mt == null) {
      return null;
    }
    String name = directWorkerName(fun.label);
    HoKey key = new HoKey(name, mt);
    ConcurrentHashMap<HoKey, HoEntry> table = HO_TABLES.get(fun.code.getClass());
    HoEntry entry = table.get(key);
    if (entry == null) {
      entry = discoverHo(fun, name, mt);
      HoEntry prev = table.putIfAbsent(key, entry);
      if (prev != null) {
        entry = prev;
      }
    }
    if (entry.miss()) {
      return null;
    }
    // Fresh target per resolution: bind the receiver and this Pap's prefix
    // captures now (never cached, never shared), so different captures
    // over the same worker can never alias and no capture roots in static
    // state. Binding failures (a pathological handle) miss instead of
    // throwing into generated code.
    //
    // See Note [B3 Direct-Worker Name Outlining]: the capture-bind tail
    // runs once per resolution hit, so it lives in the cold
    // `bindHoCaptures` helper; the hot `resolveHo` body keeps only the
    // gates and the table probe.
    try {
      MethodHandle mh = entry.mh().bindTo(fun.code);
      return bindHoCaptures(mh, pap, capReps, wordResult);
    } catch (RuntimeException e) {
      return null;
    }
  }

  /**
   * Cold capture-bind tail of {@link #resolveHo} (See Note [B3
   * Direct-Worker Name Outlining]): binds this Pap's prefix captures into
   * a fresh target. Throws exactly as the inline sequence did; the caller
   * maps binding failures to a miss.
   */
  private static Object bindHoCaptures(MethodHandle mh, Pap pap, byte[] capReps, boolean wordResult) {
    long capW0 = 0L;
    long capW1 = 0L;
    Object capR0 = null;
    Object capR1 = null;
    int n = capReps.length;
    if (n > 0) {
      // Scalar capture lanes first (the gates admit at most two prefix
      // captures); the common 1/2-capture binds below pass them straight
      // to insertArguments instead of staging them through an intermediate
      // Object[] caps array that insertArguments then copies again.
      int wi = 0;
      int ri = 0;
      Object p0 = null;
      Object p1 = null;
      for (int i = 0; i < n; i++) {
        if (capReps[i] == Abi.REP_REF) {
          Object rv = pap.refAt(ri);
          if (i == 0) {
            p0 = rv;
          } else if (i == 1) {
            p1 = rv;
          }
          if (ri == 0) {
            capR0 = rv;
          } else {
            capR1 = rv;
          }
          ri++;
        } else {
          long wv = pap.wordAt(wi);
          if (i == 0) {
            p0 = wv;
          } else if (i == 1) {
            p1 = wv;
          }
          if (wi == 0) {
            capW0 = wv;
          } else {
            capW1 = wv;
          }
          wi++;
        }
      }
      if (n == 1) {
        mh = MethodHandles.insertArguments(mh, 1, p0);
      } else if (n == 2) {
        mh = MethodHandles.insertArguments(mh, 1, p0, p1);
      } else {
        // Defensive totality beyond the admitted <=2 captures (w290):
        // unreachable under the resolve gates today, but if a future gate
        // widens the prefix each capture binds at its own growing
        // position (1+i) instead of staging through an Object[n] array
        // that insertArguments would copy again. The scalar lanes above
        // (capW0/capR0/... first-two bookkeeping) are untouched.
        int cwi = 0;
        int cri = 0;
        for (int i = 0; i < n; i++) {
          if (capReps[i] == Abi.REP_REF) {
            mh = MethodHandles.insertArguments(mh, 1 + i, pap.refAt(cri++));
          } else {
            mh = MethodHandles.insertArguments(mh, 1 + i, pap.wordAt(cwi++));
          }
        }
      }
    }
    return new HoTarget(mh, wordResult, capW0, capW1, capR0, capR1);
  }

  /*
   * Wave 31 / W28F: lane-exact worker type shapes are
   * {@code (Fiber, capturesInOrder..., callArgsInOrder..., int) ->
   * long/Object}; only long/Object lanes resolve (see the cached
   * wrapper below and the direct builder it delegates to on a miss).
   */
  /**
   * Cached shape lookup (w290): packs the shape into one {@code long}
   * (result lane + capture reps + the four counts, 8 bits each) and
   * serves the {@link MethodType} from {@link #HO_METHOD_TYPES} with
   * zero array allocation on a hit. Returns null exactly when
   * {@link #hoMethodTypeDirect} does (nulls are never cached: a miss
   * shape recomputes and still misses, preserving fail-closed totality).
   * Negative lane counts refuse here instead of sizing a negative array
   * in the direct builder.
   */
  private static MethodType hoMethodType(
      byte[] capReps, int words, int refs, int nWords, int nRefs, boolean wordResult) {
    if (capReps == null || capReps.length != words + refs || nWords < 0 || nRefs < 0) {
      return null;
    }
    Long packed = hoMtPack(capReps, words, refs, nWords, nRefs, wordResult);
    if (packed != null) {
      MethodType hit = HO_METHOD_TYPES.get(packed);
      if (hit != null) {
        return hit;
      }
    }
    MethodType mt = hoMethodTypeDirect(capReps, words, refs, nWords, nRefs, wordResult);
    if (mt != null && packed != null && HO_METHOD_TYPES.size() < HO_METHOD_TYPE_LIMIT) {
      MethodType prev = HO_METHOD_TYPES.putIfAbsent(packed, mt);
      if (prev != null) {
        return prev;
      }
    }
    return mt;
  }

  /**
   * Pack a cache-eligible shape, or null to bypass the cache (w290):
   * eligibility is every count in {@code [0,255]} and at most two
   * capture reps, so each field owns a private byte of the key and no
   * two shapes can collide. Bypassed shapes compute in
   * {@link #hoMethodTypeDirect} exactly as before.
   */
  private static Long hoMtPack(
      byte[] capReps, int words, int refs, int nWords, int nRefs, boolean wordResult) {
    if (capReps.length > 2 || words < 0 || words > 255 || refs < 0 || refs > 255
        || nWords > 255 || nRefs > 255) {
      return null;
    }
    long packed = (wordResult ? 1L : 0L)
        | ((long) words << 8) | ((long) refs << 16)
        | ((long) nWords << 24) | ((long) nRefs << 32);
    for (int i = 0; i < capReps.length; i++) {
      packed |= ((long) (capReps[i] & 0xff)) << (40 + 8 * i);
    }
    return packed;
  }

  private static MethodType hoMethodTypeDirect(
      byte[] capReps, int words, int refs, int nWords, int nRefs, boolean wordResult) {
    if (capReps == null || capReps.length != words + refs) {
      return null;
    }
    Class<?>[] params = new Class<?>[2 + capReps.length + nWords + nRefs];
    params[0] = Fiber.class;
    int seenW = 0;
    int seenR = 0;
    for (int i = 0; i < capReps.length; i++) {
      byte r = capReps[i];
      if (r == Abi.REP_REF) {
        params[1 + i] = Object.class;
        seenR++;
      } else if (r == Abi.REP_INT || r == Abi.REP_WORD) {
        params[1 + i] = long.class;
        seenW++;
      } else {
        return null;
      }
    }
    if (seenW != words || seenR != refs) {
      return null;
    }
    int base = 1 + capReps.length;
    for (int i = 0; i < nWords; i++) {
      params[base + i] = long.class;
    }
    for (int i = 0; i < nRefs; i++) {
      params[base + nWords + i] = Object.class;
    }
    params[params.length - 1] = int.class;
    try {
      return MethodType.methodType(wordResult ? long.class : Object.class, params);
    } catch (IllegalArgumentException e) {
      return null;
    }
  }

  /*
   * Note [B3 Direct-Worker Name Outlining]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * `resolveHo` runs on every higher-order call, so the hot body keeps only
   * the gates and the table probe: the worker-name rendering lives in the
   * `directWorkerName` helper below (name byte-identical), and `resolveHo`
   * itself carries zero `invokedynamic` string concatenation.
   */
  /** Cold worker-name renderer for {@link #resolveHo} (name byte-identical). */
  private static String directWorkerName(int label) {
    return "b" + label + "$jvmDirect";
  }

  /**
   * Wave 31: locate the callee's {@code b<N>$jvmDirect} worker and bind it
   * to a capture-free handle (receiver unbound: the caller binds its own
   * {@code fun.code} per resolution, so one cached handle serves every Pap
   * over the worker regardless of code identity). Only the name-exact,
   * lane-exact instance method resolves; anything else is a permanent
   * miss for this class (cached, so repeated misses cost one map probe).
   */
  private static HoEntry discoverHo(Info fun, String name, MethodType mt) {
    try {
      Method found = null;
      for (Method m : fun.code.getClass().getDeclaredMethods()) {
        if (!m.getName().equals(name)) {
          continue;
        }
        if (m.getParameterCount() != mt.parameterCount()
            || m.getReturnType() != mt.returnType()) {
          continue;
        }
        boolean lanesOk = true;
        Class<?>[] want = mt.parameterArray();
        Class<?>[] got = m.getParameterTypes();
        for (int i = 0; i < want.length; i++) {
          if (want[i] != got[i]) {
            lanesOk = false;
            break;
          }
        }
        if (!lanesOk) {
          continue;
        }
        found = m;
        break;
      }
      if (found == null) {
        return HoEntry.missed();
      }
      if (Modifier.isStatic(found.getModifiers())) {
        return HoEntry.missed();
      }
      found.setAccessible(true);
      return HoEntry.hit(MethodHandles.publicLookup().unreflect(found));
    } catch (RuntimeException | IllegalAccessException e) {
      return HoEntry.missed();
    }
  }

  /**
   * Wave 31: call a resolved {@code (long, long) -> long} target. A {@link
   * StackOverflowError} (bounded-depth defensive bounce, INV-STACK-005) or a
   * worker {@link RuntimeException} bounces: the helper records a transient
   * yield-style abort and answers a dummy, so the caller takes the shared
   * explicit-stack fallback with exact semantics. Every other {@link
   * Throwable} (notably {@link OutOfMemoryError}, {@link LinkageError} such
   * as a shape mismatch, and thread-kill signals) is rethrown, never
   * swallowed: masking resource exhaustion or a broken handle as a
   * transient yield would corrupt scheduling and hide the defect.
   */
  public static long hoCallWW(Object h, Fiber f, long a0, long a1, int depth) {
    HoTarget t = (HoTarget) h;
    try {
      return (long) t.mh.invokeExact(f, a0, a1, depth);
    } catch (StackOverflowError | RuntimeException e) {
      abortYield(f);
      return 0L;
    } catch (Throwable th) {
      JvmDirectSupport.<RuntimeException>sneakyThrow(th);
      throw new AssertionError("unreachable");
    }
  }

  /** Wave 31: call a resolved {@code (long) -> long} target (same contract). */
  public static long hoCallW(Object h, Fiber f, long a0, int depth) {
    HoTarget t = (HoTarget) h;
    try {
      return (long) t.mh.invokeExact(f, a0, depth);
    } catch (StackOverflowError | RuntimeException e) {
      abortYield(f);
      return 0L;
    } catch (Throwable th) {
      JvmDirectSupport.<RuntimeException>sneakyThrow(th);
      throw new AssertionError("unreachable");
    }
  }

  /** Wave 31: call a resolved {@code (Object) -> Object} target (same contract). */
  public static Object hoCallR(Object h, Fiber f, Object a0, int depth) {
    HoTarget t = (HoTarget) h;
    try {
      return (Object) t.mh.invokeExact(f, a0, depth);
    } catch (StackOverflowError | RuntimeException e) {
      abortYield(f);
      return null;
    } catch (Throwable th) {
      JvmDirectSupport.<RuntimeException>sneakyThrow(th);
      throw new AssertionError("unreachable");
    }
  }

  /**
   * Wave 31: call a resolved {@code (Object, Object) -> Object} target
   * (same contract as {@link #hoCallR}): two reference call arguments with
   * no capture (a captured reference plus one call argument binds down to
   * the single-argument {@link #hoCallR} shape).
   */
  public static Object hoCallRR(Object h, Fiber f, Object a0, Object a1, int depth) {
    HoTarget t = (HoTarget) h;
    try {
      return (Object) t.mh.invokeExact(f, a0, a1, depth);
    } catch (StackOverflowError | RuntimeException e) {
      abortYield(f);
      return null;
    } catch (Throwable th) {
      JvmDirectSupport.<RuntimeException>sneakyThrow(th);
      throw new AssertionError("unreachable");
    }
  }

  @SuppressWarnings("unchecked")
  private static <T extends Throwable> void sneakyThrow(Throwable th) throws T {
    throw (T) th;
  }
}
