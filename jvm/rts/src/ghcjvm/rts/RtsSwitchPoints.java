// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MutableCallSite;
import java.lang.invoke.SwitchPoint;
import java.lang.invoke.VarHandle;
import java.lang.ref.WeakReference;
import java.util.function.BooleanSupplier;

/**
 * Whole-world speculative fast-path guards (Wave 13-0).
 *
 * <p>Six monotonic one-way guards (plus one folded conjunction). Each pairs
 * a {@link SwitchPoint} with a {@code private static final MutableCallSite}
 * plus its {@code private static final MethodHandle} dynamic invoker
 * (initialized to {@code MethodHandles.constant(boolean.class, true)}) and a
 * {@code private static volatile boolean} flag. Hot callers gate on {@code
 * INVOKER_*.invokeExact()}: while valid, C2 / GraalVM 25 folds the guard to
 * zero instructions (0 ARM64 {@code ldar}s). The first operation that would
 * falsify a guard flips its flag inside a synchronized one-way helper, swaps
 * the call-site target to constant-false, and calls {@link
 * MutableCallSite#syncAll} plus {@link SwitchPoint#invalidateAll}, which
 * brings every JVM thread to a global safepoint, so no thread can observe
 * the fast path after the mutation it guards against. Both {@code
 * MethodHandle} callers ({@code invokeExact()}) and plain RTS callers
 * ({@code is*()}) share the same unified state.
 *
 * <p>Guards (see {@code TODO.md} line 34, plus Wave 19 Track 4 line 95):
 *
 * <ol>
 *   <li>{@code SP_SINGLE_CAPABILITY} — holds while only 1 RTS capability is
 *       active and no foreign OS-thread FFM callback has entered the runtime.
 *       Invalidated before starting capability {@code >= 2} ({@link
 *       Scheduler} constructor / {@code bindCarrier}) or entering a
 *       non-owner foreign callback ({@link BoundThread}).
 *   <li>{@code SP_NO_PIN_OR_SHRINK} — holds while no initially-unpinned
 *       mutable {@code ByteArray} has ever been pinned and no {@code
 *       ByteArray} has ever been shrunk. Wired ready for W13-1 ({@code
 *       ByteArray} calls {@link #invalidateNoPinOrShrink} there).
 *   <li>{@code SP_NO_COMPACT_REGIONS} — holds while no {@code Compact#}
 *       region has ever been allocated. Invalidated before creating the first
 *       {@code CompactRegion} ({@link CompactRegionOps}).
 *   <li>{@code SP_NO_PROMPTS} — holds while no delimited-continuation
 *       prompt / capture frame has ever been pushed. Invalidated before
 *       pushing the first prompt ({@link PromptTagOps}, {@link CaptureFrame})
 *       or capturing a continuation ({@link ContinuationCapture}).
 *   <li>{@code SP_NO_ASYNC_THROW} — holds while no {@code throwTo#} / {@code
 *       AsyncReq} has ever been queued against any fiber. Invalidated before
 *       enqueuing the first request ({@link KillThreadOps}, {@link Fiber},
 *       {@link Scheduler#throwTo}).
 *   <li>{@code SP_SINGLE_FIBER_UNBOUNDED} — holds while the run is a single
 *       unbounded Haskell fiber: {@code SP_SINGLE_CAPABILITY} is valid,
 *       {@code SP_NO_ASYNC_THROW} is valid, at most one Haskell fiber has
 *       been spawned through scheduler paths (see {@link #noteFiberSpawned})
 *       <em>and</em> at most one distinct fiber has been dispatched (see
 *       {@link #noteFiberDispatched}), and no allocation-limit /
 *       allocation-counter observation or timer / timeout / interrupt
 *       machinery has armed. The dispatch leg covers fibers that bypass the
 *       scheduler (standalone {@code new Fiber} values driven directly by
 *       {@link Dispatcher#run}): observing a second distinct live fiber at
 *       dispatch falsifies "single fiber" no matter which path created it.
 *       Invalidated <em>before</em>
 *       the second fiber is enqueued, before any {@code throwTo}, before
 *       arming an allocation limit or installing an allocation counter
 *       ({@link AllocationCounterOps#setCurrent},
 *       {@link AllocationCounterOps#setOther}), and before timer / timeout /
 *       signal-interrupt / shutdown activity. While valid, generated
 *       backedges may skip the fuel decrement (the invalidation safepoint
 *       precedes any delivery, so an interrupt still terminates loops
 *       promptly) and charges may skip the atomic/limit slow path — but the
 *       charge <em>store itself</em> is never elided, so {@code
 *       getAllocationCounter} keeps observing every allocation
 *       (AllocationChargeCheck.afterSuccessOnly/isolation pin this).
 * </ol>
 *
 * <p>Invalidation is idempotent: a fast-path {@code if (!flag) return;}
 * outside the lock means repeated {@code pin()} / {@code shrink()} / {@code
 * throwTo#} calls after the first pay no {@code invalidateAll} safepoint
 * cost. The guards never flip back except under {@link #resetForTests},
 * which reinstalls fresh {@code SwitchPoint}s plus constant-true call-site
 * targets (published via {@code MutableCallSite.syncAll}) under lock for
 * isolated unit tests (matching
 * {@code profiles/initial-profile.json} {@code registry_reset_in_tests}:
 * a registry reset between links in tests).
 *
 * <p>Deliberately absent from {@link Loader#RTS_ALLOWLIST}: generated
 * bytecode never names this class; only RTS helpers call it internally
 * (W13-2 owns {@code Loader.java}).
 */
public final class RtsSwitchPoints {
  private RtsSwitchPoints() {}

  /** Leaf lock for one-way transitions and test resets. Never held with RTS locks. */
  private static final Object LOCK = new Object();

  private static volatile boolean singleCapabilityActive = true;
  private static volatile boolean noPinOrShrink = true;
  private static volatile boolean noCompactRegions = true;
  private static volatile boolean noPrompts = true;
  private static volatile boolean noAsyncThrow = true;
  private static volatile boolean singleFiberUnbounded = true;

  /**
   * Slice-1 profiling gates (See Note [Cost-Centre Stacks and -xc Exception Traces]).
   * Plain runtime options, not speculation guards: both start {@code false}
   * and, since W286-e15, probes read them through folded
   * {@code MCS_PROFILING_ENABLED}/{@code MCS_XC_ENABLED} sites (constant-
   * folded while steady) instead of a volatile read per call. Armed by
   * {@link ProfReportEmitter#apply} from {@code -prof} / {@code +RTS -p}
   * ({@code profilingEnabled}) and {@code +RTS -xc} ({@code xcEnabled});
   * cleared by {@link #resetForTests}.
   */
  private static volatile boolean profilingEnabled = false;
  private static volatile boolean xcEnabled = false;

  /**
   * W286-e15: folded steady-state form of the two gates above. Declared
   * (and initialized to constant-false) <em>before</em> the launch-props
   * static block below so arming during class init can publish through
   * the sites. While steady, C2/Graal fold {@code INVOKER_*.invokeExact()}
   * to a constant, so the always-off probes in {@code ProfReportEmitter} /
   * {@code CostCentreStack} pay zero instructions instead of a volatile
   * read per call; the volatiles remain the deopt fallback and the
   * change-only idempotence source. Unlike the one-way speculation guards
   * these sites flip both ways (arming is a plain runtime option), each
   * flip published with {@link MutableCallSite#syncAll}.
   */
  private static final MutableCallSite MCS_PROFILING_ENABLED =
      new MutableCallSite(MethodHandles.constant(boolean.class, false));
  private static final MutableCallSite MCS_XC_ENABLED =
      new MutableCallSite(MethodHandles.constant(boolean.class, false));
  private static final MethodHandle INVOKER_PROFILING_ENABLED =
      MCS_PROFILING_ENABLED.dynamicInvoker();
  private static final MethodHandle INVOKER_XC_ENABLED = MCS_XC_ENABLED.dynamicInvoker();

  private static final MethodHandle CONSTANT_TRUE =
      MethodHandles.constant(boolean.class, true);
  private static final MethodHandle CONSTANT_FALSE =
      MethodHandles.constant(boolean.class, false);

  /**
   * W286-e15: the single folded-check shape shared by every {@code is*}
   * predicate — one {@code invokeExact} exception table in one place
   * instead of seven copies. The fallback supplier runs only on the
   * throw path (interpreted/deopt); call sites pass non-capturing
   * suppliers over the volatile flags, so the verdict is identical.
   */
  private static boolean folded(MethodHandle invoker, BooleanSupplier fallback) {
    try {
      return (boolean) invoker.invokeExact();
    } catch (Throwable t) {
      return fallback.getAsBoolean();
    }
  }

  static {
    // Launch seam for the driver profiling flags: the CLI maps
    // -prof / +RTS -p onto -Dghcjvm.rts.prof=true (and -px /
    // +RTS -xc onto -Dghcjvm.rts.xc=true); honoring them here keeps
    // every launcher consistent without touching hot paths (one
    // class-init read; the gates stay plain volatiles). Arming only:
    // a false/absent property never disarms an apply() decision, and
    // resetForTests() still restores both gates to false.
    applySystemProperties();
  }

  /**
   * Arms the Slice-1 profiling gates from the launch properties
   * (see the static initializer). Idempotent and monotonic: only
   * ever arms, never disarms. Test-only callers pair explicit
   * arming with {@link #resetForTests} afterwards.
   */
  public static void applySystemProperties() {
    // W286-e15: steady-state repeats (both gates already armed) skip the
    // property lookups entirely; arming routes through the change-only
    // setters so each folded site flips at most once here.
    if (profilingEnabled && xcEnabled) {
      return;
    }
    boolean prof;
    boolean xc;
    try {
      prof = Boolean.parseBoolean(System.getProperty("ghcjvm.rts.prof", "false"));
      xc = Boolean.parseBoolean(System.getProperty("ghcjvm.rts.xc", "false"));
    } catch (SecurityException e) {
      return;
    }
    if (prof) {
      setProfilingEnabled(true);
    }
    if (xc) {
      setXcEnabled(true);
    }
  }

  /**
   * True once {@code -prof} / {@code +RTS -p} (or tests) armed profiling.
   * W286-e15: single folded {@code MCS_PROFILING_ENABLED} check (constant-
   * folded while steady); the volatile is the fallback only.
   */
  public static boolean isProfilingEnabled() {
    return folded(INVOKER_PROFILING_ENABLED, () -> profilingEnabled);
  }

  /** True once {@code +RTS -xc} (or tests) armed exception CCS traces. */
  public static boolean isXcEnabled() {
    return folded(INVOKER_XC_ENABLED, () -> xcEnabled);
  }

  /** W286-e15: either profiling gate, as two folded checks (one per site). */
  public static boolean isProfilingOrXcEnabled() {
    return folded(INVOKER_PROFILING_ENABLED, () -> profilingEnabled)
        || folded(INVOKER_XC_ENABLED, () -> xcEnabled);
  }

  /** Arm or disarm {@code .prof} attribution. Idempotent; steady-state calls are free. */
  public static void setProfilingEnabled(boolean enabled) {
    if (profilingEnabled == enabled) {
      return;
    }
    synchronized (LOCK) {
      if (profilingEnabled == enabled) {
        return;
      }
      profilingEnabled = enabled;
      flipTo(MCS_PROFILING_ENABLED, enabled);
    }
  }

  /** Arm or disarm {@code -xc} exception traces. Idempotent; steady-state calls are free. */
  public static void setXcEnabled(boolean enabled) {
    if (xcEnabled == enabled) {
      return;
    }
    synchronized (LOCK) {
      if (xcEnabled == enabled) {
        return;
      }
      xcEnabled = enabled;
      flipTo(MCS_XC_ENABLED, enabled);
    }
  }

  /** W286-e15: publish one folded gate's new steady verdict JVM-wide. */
  private static void flipTo(MutableCallSite site, boolean value) {
    site.setTarget(value ? CONSTANT_TRUE : CONSTANT_FALSE);
    MutableCallSite.syncAll(new MutableCallSite[] {site});
  }

  /**
   * Haskell fibers spawned so far (scheduler fork/root/upcall/finalizer
   * paths call {@link #noteFiberSpawned} before publication). Guarded by
   * {@link #LOCK}. Test-only standalone {@code new Fiber(...)} values never
   * pass through a scheduler and are not counted: they are harness
   * scaffolding, not spawned Haskell threads.
   */
  private static int fiberSpawnTotal = 0;

  /**
   * First distinct fiber observed at dispatch (see {@link #noteFiberDispatched}).
   * A {@link WeakReference} so the record never retains a dead fiber: a
   * collected first fiber reads as "none recorded", which is exact (only live
   * fibers falsify "single fiber"). Guarded by {@link #LOCK} on the slow path;
   * the volatile read on the fast path is a single reference load.
   */
  private static volatile WeakReference<Fiber> firstDispatchedFiber =
      new WeakReference<>(null);

  private static SwitchPoint spSingleCapability = new SwitchPoint();
  private static SwitchPoint spNoPinOrShrink = new SwitchPoint();
  private static SwitchPoint spNoCompactRegions = new SwitchPoint();
  private static SwitchPoint spNoPrompts = new SwitchPoint();
  private static SwitchPoint spNoAsyncThrow = new SwitchPoint();
  private static SwitchPoint spSingleFiberUnbounded = new SwitchPoint();

  /**
   * W21-5: true {@code static final MutableCallSite} guards. Each pairs a
   * {@code static final} call site with its {@code static final} dynamic
   * invoker, initialized to {@code MethodHandles.constant(boolean.class,
   * true)}. Hot production callers gate on {@code INVOKER_*.invokeExact()}:
   * while the target is the constant-true handle, HotSpot C2 and GraalVM
   * fold the guard to zero instructions (0 ARM64 {@code ldar} volatile
   * reads). The first falsifying operation swaps the target to
   * constant-false and calls {@link MutableCallSite#syncAll} <em>before</em>
   * the guarded mutation becomes visible, so no thread observes the fast
   * path afterwards. The {@code private static volatile boolean} flags above
   * remain as the interpreted/deopt fallback and as the single source of
   * invalidation idempotence ({@code if (!flag) return;} outside the lock).
   */
  private static final MutableCallSite MCS_SINGLE_CAPABILITY =
      new MutableCallSite(MethodHandles.constant(boolean.class, true));
  private static final MutableCallSite MCS_NO_PIN_OR_SHRINK =
      new MutableCallSite(MethodHandles.constant(boolean.class, true));
  private static final MutableCallSite MCS_NO_COMPACT_REGIONS =
      new MutableCallSite(MethodHandles.constant(boolean.class, true));
  private static final MutableCallSite MCS_NO_PROMPTS =
      new MutableCallSite(MethodHandles.constant(boolean.class, true));
  private static final MutableCallSite MCS_NO_ASYNC_THROW =
      new MutableCallSite(MethodHandles.constant(boolean.class, true));
  private static final MutableCallSite MCS_SINGLE_FIBER_UNBOUNDED =
      new MutableCallSite(MethodHandles.constant(boolean.class, true));
  /**
   * W21-5: conjunction of {@code SP_SINGLE_CAPABILITY} and {@code
   * SP_NO_PIN_OR_SHRINK} as one folded guard, so {@code ByteArray} scalar
   * fast paths and {@code Addr} lanes pay a single constant-folded check.
   * Invalidated by both {@link #invalidateSingleCapability} and {@link
   * #invalidateNoPinOrShrink}; reset by {@link #resetForTests}.
   */
  private static final MutableCallSite MCS_SINGLE_CAP_NO_PIN_OR_SHRINK =
      new MutableCallSite(MethodHandles.constant(boolean.class, true));

  private static final MethodHandle INVOKER_SINGLE_CAPABILITY =
      MCS_SINGLE_CAPABILITY.dynamicInvoker();
  private static final MethodHandle INVOKER_NO_PIN_OR_SHRINK =
      MCS_NO_PIN_OR_SHRINK.dynamicInvoker();
  private static final MethodHandle INVOKER_NO_COMPACT_REGIONS =
      MCS_NO_COMPACT_REGIONS.dynamicInvoker();
  private static final MethodHandle INVOKER_NO_PROMPTS =
      MCS_NO_PROMPTS.dynamicInvoker();
  private static final MethodHandle INVOKER_NO_ASYNC_THROW =
      MCS_NO_ASYNC_THROW.dynamicInvoker();
  private static final MethodHandle INVOKER_SINGLE_FIBER_UNBOUNDED =
      MCS_SINGLE_FIBER_UNBOUNDED.dynamicInvoker();
  private static final MethodHandle INVOKER_SINGLE_CAP_NO_PIN_OR_SHRINK =
      MCS_SINGLE_CAP_NO_PIN_OR_SHRINK.dynamicInvoker();

  /**
   * True while only 1 RTS capability is active and no foreign callback has
   * entered. W21-5: production reads go through the {@code static final}
   * {@code INVOKER_SINGLE_CAPABILITY.invokeExact()} (C2/Graal-folded to 0
   * instructions while valid); the volatile flag is the fallback only.
   */
  public static boolean isSingleCapability() {
    return folded(INVOKER_SINGLE_CAPABILITY, () -> singleCapabilityActive);
  }

  /**
   * W13-4 single-carrier fast path: the one thread allowed to take the
   * zero-epoch Tier-0 lane in {@code ByteArray} scalar ops. Set only while a
   * Scheduler capability-0 run holds the single-capability speculation on
   * this thread (see {@code Scheduler.bindCarrier}); null everywhere else:
   * standalone multi-threaded unit tests, carriers {@code >= 1}, FFM
   * upcalls on foreign threads, and bound threads never register. A single
   * carrier cannot {@code pin()} or {@code shrink()} while itself
   * mid-{@code readInt8}/{@code writeInt8} (same-thread sequentiality), so
   * the epoch barriers are dead weight there; the epoch still guards every
   * other thread, including all standalone-test threads (registration null).
   *
   * <p>Contract: the registration is non-null only during Scheduler runs,
   * where {@code pin()}/{@code shrink()}/{@code resize()} are guest RTS ops
   * executing only on capability carriers. An off-carrier raw Java thread
   * mutating lifecycle state during a registered run is outside the guest
   * contract (no happens-before exists for it even under the epoch).
   */
  private static volatile Thread singleCarrierThread;

  /**
   * Opaque identity handle for {@link #singleCarrierThread} (See Note
   * [Single-Carrier Opaque Identity Read]). The field itself stays {@code
   * volatile} for the cross-thread registration-visibility protocol the FFM
   * upcall entries rely on; the per-operation self-equality gates below only
   * need single-copy atomicity, so they read through this handle with {@code
   * getOpaque} (a plain load, no fence) instead of an acquire.
   */
  private static final VarHandle SINGLE_CARRIER_VH = singleCarrierHandle();

  private static VarHandle singleCarrierHandle() {
    try {
      return MethodHandles.lookup()
          .findStaticVarHandle(RtsSwitchPoints.class, "singleCarrierThread", Thread.class);
    } catch (ReflectiveOperationException e) {
      throw new ExceptionInInitializerError(e);
    }
  }

  /** The registered single-carrier thread, or null outside Scheduler runs. */
  static Thread singleCarrierThread() {
    return singleCarrierThread;
  }

  /**
   * Claim the Tier-0 lane (capability 0 start under single speculation).
   * Public so compiler-tree checks (which drive RTS behavior through the
   * loader) can stage the exact single-carrier preconditions for the Wave
   * 26A dispatch-observed {@code Thunk} claim fast path; the registration
   * itself is a plain volatile write, and every widening path still funnels
   * through {@link #invalidateSingleCapability} before a second carrier
   * starts. Pair with {@link #clearSingleCarrier} (or {@link
   * #resetForTests}) in a finally block.
   */
  public static void registerSingleCarrier(Thread t) {
    singleCarrierThread = t;
  }

  /**
   * Release the Tier-0 lane when the carrier still holds it (idempotent).
   * Public for the same compiler-tree test seam as {@link
   * #registerSingleCarrier}.
   */
  public static void clearSingleCarrier(Thread t) {
    if (singleCarrierThread == t) {
      singleCarrierThread = null;
    }
  }

  /**
   * Note [Single-Carrier Identity for Non-CAS MVar/STM Fast Paths]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Every non-CAS single-capability store/commit in {@link MVar}, {@link
   * StmTxn}, and {@link TVar} (blind {@code STATE.setRelease} publishes,
   * lock-free {@code TVar} version checks plus {@code VALUE}/{@code
   * VERSION} release stores) is gated on {@link
   * #isSingleCarrierCapability()}, not merely on {@link
   * #isSingleCapability()}. {@code singleCapabilityActive} starts {@code
   * true} at JVM init and stays {@code true} across {@code new
   * Scheduler(1)} instances, so a bare {@code isSingleCapability()} check
   * admits any second OS thread (test harness thread, watch thread, or a
   * fiber mounted on a second {@code Scheduler(1)}) racing a mounted
   * fiber: Thread 1 reads the cell word, Thread 2 CAS-installs a new
   * value (or a {@code Contended} episode plus a parked waiter), and
   * Thread 1's blind release store then overwrites it — duplicate {@code
   * MVar} delivery, silent value loss, or an orphaned waiter (deadlock).
   * The thread-identity leg closes this TOCTOU: only the registered
   * carrier (see {@link Scheduler#bindCarrier}) may take the blind path;
   * every other thread — including fibers with a non-null {@code
   * mountedCap} on another scheduler — takes the CAS/locked path. Inside
   * the verified branch no concurrent Haskell writer can exist, so the
   * branch re-reads the cell with a plain ({@code VarHandle.get}) load
   * instead of a volatile ({@code ldar}) load.
   *
   * <p>Note [Single-Carrier Opaque Identity Read]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The thread-identity legs of {@link #isSingleCarrierCapability()} and
   * {@link #isSingleCarrierFast()} read {@link #singleCarrierThread} with
   * {@code VarHandle.getOpaque} ({@link #SINGLE_CARRIER_VH}) instead of a
   * volatile read. The field itself stays {@code volatile}: the FFM
   * upcall-invalidation protocol (foreign upcall entries read the
   * registration from another thread and invalidate the single-capability
   * speculation when a carrier is live) needs cross-thread registration
   * visibility, which only the volatile access provides.
   *
   * <p>The opaque read is verdict-identical to the volatile read for both
   * gates, which test only self-equality ({@code Thread.currentThread()
   * == registration}):
   * <ul>
   *   <li>A thread always observes its own latest write in program order, in
   *   every access mode, so the registered carrier still observes itself and
   *   an unbound ex-carrier still observes its own clearing write.</li>
   *   <li>Every other readable value ({@code null}, another thread) compares
   *   unequal to the reader, so staleness can only fail closed toward the
   *   CAS/locked fallback, never open it: a {@code true} verdict still
   *   requires observing the reader's own live registration while both
   *   speculation guards hold, and any real contender (second carrier,
   *   foreign entry) invalidates the speculation at a global safepoint
   *   first, forcing deoptimization and fresh reads.</li>
   * </ul>
   *
   * <p>Effect is purely cost: on AArch64 the opaque read compiles to a plain
   * load instead of an acquire ({@code ldar}), removing one fence per
   * carrier probe on every MVar flat gate, Thunk slot read/claim/publish,
   * and STM flat commit — the per-operation carrier-identity tax that grew
   * in Wave 40 — with zero behavior change (INV-RTS-004 ordering and
   * INV-RTS-002 {@code throwTo} semantics intact: no barrier is added to or
   * removed from any cell/queue protocol, and every blind store stays inside
   * the same verified branch).
   */
  public static boolean isSingleCarrierCapability() {
    // See Note [Single-Carrier Opaque Identity Read]: opaque identity leg.
    return Thread.currentThread() == SINGLE_CARRIER_VH.getOpaque() && isSingleCapability();
  }

  /**
   * W13-4 Tier-0 gate: true only on the registered single-carrier thread
   * while both the single-capability and the no-pin-or-shrink speculations
   * hold. The loser of any registration race fails the thread-identity
   * check and takes the epoch path, so the gate fails safe toward the
   * epoch everywhere except the one registered carrier. Wave 26A reuses
   * this gate for the dispatch-observed {@code Thunk} claim fast path (same
   * safepoint discipline: widening only takes effect at a global safepoint
   * via {@link #invalidateSingleCapability}, never mid-claim).
   *
   * <p>See Note [Single-Carrier Identity for Non-CAS MVar/STM Fast Paths]
   * for why the MVar/STM blind stores use {@link
   * #isSingleCarrierCapability()} instead of this conjunction.
   */
  static boolean isSingleCarrierFast() {
    // See Note [Single-Carrier Opaque Identity Read]: opaque identity leg.
    // Fused conjunction: one folded MCS invoker (single-capability AND
    // no-pin-or-shrink) instead of two separate invokeExact sites on this
    // hot gate; the verdict is identical by && associativity.
    return Thread.currentThread() == SINGLE_CARRIER_VH.getOpaque()
        && fastSingleCapNoPinOrShrink();
  }

  /**
   * True while no {@code ByteArray} has ever been pinned-from-unpinned or
   * shrunk. W21-5: production reads go through the {@code static final}
   * {@code INVOKER_NO_PIN_OR_SHRINK.invokeExact()} (C2/Graal-folded while
   * valid); the volatile flag is the fallback only.
   */
  public static boolean isNoPinOrShrink() {
    return folded(INVOKER_NO_PIN_OR_SHRINK, () -> noPinOrShrink);
  }

  /**
   * W20-1: combined single-capability zero-fence gate. True while only one RTS
   * capability is active and no array was ever pinned-from-unpinned or
   * shrunk. W21-5: delegates to {@link #fastSingleCapNoPinOrShrink()}, so
   * C2/Graal fold the single {@code MCS_SINGLE_CAP_NO_PIN_OR_SHRINK} invoker
   * to a constant {@code true} while both specs hold and JIT-compiled scalar
   * loops observe zero fence traffic; the volatile conjunction inside the
   * fallback is the interpreted / deopt path only.
   */
  public static boolean isSingleCapabilityAndNoPinOrShrink() {
    return fastSingleCapNoPinOrShrink();
  }

  /**
   * W21-5: single folded production check for {@code SP_SINGLE_CAPABILITY
   * && SP_NO_PIN_OR_SHRINK} used by {@code ByteArray} / {@code Addr} hot
   * paths. Goes through the {@code static final} {@code
   * INVOKER_SINGLE_CAP_NO_PIN_OR_SHRINK.invokeExact()}, which C2/Graal fold
   * to a constant while both speculations hold; the volatile conjunction is
   * the fallback only.
   */
  public static boolean fastSingleCapNoPinOrShrink() {
    return folded(INVOKER_SINGLE_CAP_NO_PIN_OR_SHRINK, () -> singleCapabilityActive && noPinOrShrink);
  }

  /** True while no {@code Compact#} region has ever been allocated. */
  public static boolean isNoCompactRegions() {
    return folded(INVOKER_NO_COMPACT_REGIONS, () -> noCompactRegions);
  }

  /** True while no prompt / capture frame has ever been pushed. */
  public static boolean isNoPrompts() {
    return folded(INVOKER_NO_PROMPTS, () -> noPrompts);
  }

  /** True while no {@code throwTo#} / {@code AsyncReq} has ever been queued. */
  public static boolean isNoAsyncThrow() {
    return folded(INVOKER_NO_ASYNC_THROW, () -> noAsyncThrow);
  }

  /**
   * Raw-volatile pending-async probe for {@code Apply.directGateOpen}:
   * {@code !noAsyncThrow && f.hasPendingAsync()}. Reads the raw volatile
   * flag, never the folded {@link #isNoAsyncThrow} MCS guard: two
   * concurrent invalidators can race MCS publication, so a folded guard
   * may lag the flag, while the volatile write lands before the queue
   * mutation on every production path ({@code Fiber.enqueueAsync}
   * invalidates before {@code addFirst}; the masked-slot install in
   * {@code Scheduler.tryMaskedFastThrowToLocked} runs only inside
   * {@code Scheduler.throwTo}, after its entry invalidation). While the
   * flag still reads true the queue was empty at this read's
   * linearization point, so the lock-backed probe is skipped entirely.
   */
  static boolean mayHavePendingAsync(Fiber f) {
    return !noAsyncThrow && f.hasPendingAsync();
  }

  /**
   * Raw-volatile {@code noAsyncThrow} read for non-parking probes
   * (see {@link Apply#drainGateOpenNoLock}): {@code true} proves no
   * async request can be queued (the flag flips before every queue
   * mutation), so the lock-backed probe can be skipped entirely;
   * {@code false} means that probe would be owed and a non-parking
   * caller must fail closed instead of taking {@code RtsLock.LOCK}.
   */
  static boolean noAsyncThrowRaw() {
    return noAsyncThrow;
  }

  /**
   * True while the single-fiber unbounded fast path holds: the dedicated
   * flag is still set <em>and</em> both composed speculations still hold.
   * The flag itself is invalidated eagerly at every composing transition
   * (capability expansion, async throw, second spawn, alloc arming, timer /
   * interrupt / shutdown), so the conjunction only closes races where a
   * composing guard flipped first through its own entry.
   */
  public static boolean isSingleFiberUnbounded() {
    return folded(
        INVOKER_SINGLE_FIBER_UNBOUNDED,
        () -> singleFiberUnbounded && singleCapabilityActive && noAsyncThrow);
  }

  /**
   * W24: same predicate under the name the {@code $jvmDirect} fuel gate
   * uses. Generated {@code $jvmDirect} bodies may not reference this class
   * (the Loader allowlist rejects it, ADR 0012 sandboxing), so the compiler
   * inlines the <em>negation</em> of this gate as a per-fiber {@code
   * Fiber#fuel} countdown: while the unbounded fast path holds, fuel is
   * never consumed; once it falls, every quantum boundary decrements fuel
   * and bails out at zero (INV-STACK-004). Kept as a separate method so
   * call sites read intent, not history.
   */
  public static boolean isSingleFiberUnboundedFast() {
    return isSingleFiberUnbounded();
  }

  /** Hot-loop predicate for the single-capability fast path. */
  public static MethodHandle mhSingleCapability() {
    return INVOKER_SINGLE_CAPABILITY;
  }

  /** Hot-loop predicate for the no-pin-or-shrink fast path. */
  public static MethodHandle mhNoPinOrShrink() {
    return INVOKER_NO_PIN_OR_SHRINK;
  }

  /** Hot-loop predicate for the no-compact-regions fast path. */
  public static MethodHandle mhNoCompactRegions() {
    return INVOKER_NO_COMPACT_REGIONS;
  }

  /** Hot-loop predicate for the no-prompts fast path. */
  public static MethodHandle mhNoPrompts() {
    return INVOKER_NO_PROMPTS;
  }

  /** Hot-loop predicate for the no-async-throw fast path. */
  public static MethodHandle mhNoAsyncThrow() {
    return INVOKER_NO_ASYNC_THROW;
  }

  /** Hot-loop predicate for the single-fiber unbounded fast path. */
  public static MethodHandle mhSingleFiberUnbounded() {
    return INVOKER_SINGLE_FIBER_UNBOUNDED;
  }

  /** Hot-loop predicate for the profiling gate (W286-e15). */
  public static MethodHandle mhProfilingEnabled() {
    return INVOKER_PROFILING_ENABLED;
  }

  /** Hot-loop predicate for the {@code -xc} gate (W286-e15). */
  public static MethodHandle mhXcEnabled() {
    return INVOKER_XC_ENABLED;
  }

  /**
   * W21-5: hot-loop predicate for the combined single-capability +
   * no-pin-or-shrink fast path used by {@code ByteArray} / {@code Addr}.
   */
  public static MethodHandle mhSingleCapNoPinOrShrink() {
    return INVOKER_SINGLE_CAP_NO_PIN_OR_SHRINK;
  }

  /**
   * Record one spawned Haskell fiber; invalidate {@code
   * SP_SINGLE_FIBER_UNBOUNDED} before the second fiber becomes visible.
   * Scheduler fork/root/upcall/finalizer paths call this <em>before</em>
   * the enqueue that publishes the new fiber. Idempotent afterwards.
   */
  public static void noteFiberSpawned() {
    synchronized (LOCK) {
      if (!singleFiberUnbounded) {
        return;
      }
      fiberSpawnTotal++;
      if (fiberSpawnTotal >= 2) {
        // W21-5: retire through the locked leg so the folded
        // MCS_SINGLE_FIBER_UNBOUNDED target flips to constant-false with a
        // syncAll fence, exactly like invalidateSingleFiberUnbounded. A bare
        // flag write plus SwitchPoint.invalidateAll would leave the
        // INVOKER_SINGLE_FIBER_UNBOUNDED target reading true after the
        // second spawn.
        invalidateSingleFiberUnboundedLocked();
      }
    }
  }

  /** Haskell fibers spawned so far (test introspection). */
  static int fiberSpawnTotal() {
    synchronized (LOCK) {
      return fiberSpawnTotal;
    }
  }

  /**
   * Record one dispatched fiber; invalidate {@code SP_SINGLE_FIBER_UNBOUNDED}
   * when a second <em>distinct live</em> fiber is observed. Called at {@link
   * Dispatcher#run} entry, so it covers every execution path — including
   * standalone {@code new Fiber} values driven directly by tests, which never
   * pass through the counted scheduler spawn paths. A collected first fiber
   * reads as unrecorded (only live fibers falsify "single fiber"), and two
   * dispatches of the same fiber are a no-op, so single-fiber runs (production
   * and single-fiber tests) keep the guard. Idempotent after invalidation:
   * the fast path is two volatile reads, and the slow path runs at most once
   * per guard era (plus once per newly recorded first fiber).
   */
  public static void noteFiberDispatched(Fiber f) {
    if (f == null || !singleFiberUnbounded) {
      return;
    }
    WeakReference<Fiber> ref = firstDispatchedFiber;
    if (ref != null && ref.get() == f) {
      return;
    }
    synchronized (LOCK) {
      if (!singleFiberUnbounded) {
        return;
      }
      WeakReference<Fiber> cur = firstDispatchedFiber;
      Fiber first = cur == null ? null : cur.get();
      if (first == null) {
        firstDispatchedFiber = new WeakReference<>(f);
        return;
      }
      if (first != f) {
        invalidateSingleFiberUnboundedLocked();
      }
    }
  }

  /**
   * W21-5: swap a call-site target to constant-false and publish it JVM-wide
   * <em>before</em> the guarded mutation becomes visible. {@link
   * MutableCallSite#syncAll} is the cross-thread publication fence that a
   * bare {@code SwitchPoint.invalidateAll} safepoint does not give to
   * straight-line compiled guards on its own.
   */
  private static void flipToFalse(MutableCallSite... sites) {
    for (MutableCallSite site : sites) {
      site.setTarget(CONSTANT_FALSE);
    }
    MutableCallSite.syncAll(sites);
  }

  /** One-way: end single-capability speculation at a global safepoint. Idempotent. */
  public static void invalidateSingleCapability() {
    if (!singleCapabilityActive) {
      return;
    }
    synchronized (LOCK) {
      if (!singleCapabilityActive) {
        return;
      }
      singleCapabilityActive = false;
      // W13-4: drop the Tier-0 registration BEFORE the SwitchPoint flips,
      // so no thread can observe (single valid, stale carrier) afterwards.
      // Runs before starting capability >= 2 and before off-carrier FFM
      // upcall / bound-thread entry; the loser of any registration race
      // fails the thread-identity check and takes the epoch path.
      singleCarrierThread = null;
      // W21-5: retire the folded MCS guards before the mutation lands.
      flipToFalse(MCS_SINGLE_CAPABILITY, MCS_SINGLE_CAP_NO_PIN_OR_SHRINK);
      SwitchPoint.invalidateAll(new SwitchPoint[] {spSingleCapability});
      // A second capability ends single-fiber unbounded speculation too.
      invalidateSingleFiberUnboundedLocked();
    }
  }

  /** One-way: end no-pin-or-shrink speculation at a global safepoint. Idempotent. */
  public static void invalidateNoPinOrShrink() {
    if (!noPinOrShrink) {
      return;
    }
    synchronized (LOCK) {
      if (!noPinOrShrink) {
        return;
      }
      noPinOrShrink = false;
      // W21-5: retire the folded MCS guards before the mutation lands.
      flipToFalse(MCS_NO_PIN_OR_SHRINK, MCS_SINGLE_CAP_NO_PIN_OR_SHRINK);
      SwitchPoint.invalidateAll(new SwitchPoint[] {spNoPinOrShrink});
    }
  }

  /** One-way: end no-compact-regions speculation at a global safepoint. Idempotent. */
  public static void invalidateNoCompactRegions() {
    if (!noCompactRegions) {
      return;
    }
    synchronized (LOCK) {
      if (!noCompactRegions) {
        return;
      }
      noCompactRegions = false;
      // W21-5: retire the folded MCS guard before the mutation lands.
      flipToFalse(MCS_NO_COMPACT_REGIONS);
      SwitchPoint.invalidateAll(new SwitchPoint[] {spNoCompactRegions});
    }
  }

  /** One-way: end no-prompts speculation at a global safepoint. Idempotent. */
  public static void invalidateNoPrompts() {
    if (!noPrompts) {
      return;
    }
    synchronized (LOCK) {
      if (!noPrompts) {
        return;
      }
      noPrompts = false;
      // W21-5: retire the folded MCS guard before the mutation lands.
      flipToFalse(MCS_NO_PROMPTS);
      SwitchPoint.invalidateAll(new SwitchPoint[] {spNoPrompts});
    }
  }

  /** One-way: end no-async-throw speculation at a global safepoint. Idempotent. */
  public static void invalidateNoAsyncThrow() {
    if (!noAsyncThrow) {
      return;
    }
    synchronized (LOCK) {
      if (!noAsyncThrow) {
        return;
      }
      noAsyncThrow = false;
      // W21-5: retire the folded MCS guard before the mutation lands.
      flipToFalse(MCS_NO_ASYNC_THROW);
      SwitchPoint.invalidateAll(new SwitchPoint[] {spNoAsyncThrow});
      // Any throwTo ends single-fiber unbounded speculation too.
      invalidateSingleFiberUnboundedLocked();
    }
  }

  /**
   * One-way: end single-fiber unbounded speculation at a global safepoint.
   * Idempotent. Call <em>before</em> the falsifying mutation becomes
   * visible: the second fiber enqueue, allocation-limit / counter arming,
   * timer / timeout / signal-interrupt activity, or scheduler shutdown.
   */
  public static void invalidateSingleFiberUnbounded() {
    if (!singleFiberUnbounded) {
      return;
    }
    synchronized (LOCK) {
      invalidateSingleFiberUnboundedLocked();
    }
  }

  /** LOCK-held leg of {@link #invalidateSingleFiberUnbounded}. */
  private static void invalidateSingleFiberUnboundedLocked() {
    if (!singleFiberUnbounded) {
      return;
    }
    singleFiberUnbounded = false;
    // W21-5: retire the folded MCS guard before the mutation lands.
    flipToFalse(MCS_SINGLE_FIBER_UNBOUNDED);
    SwitchPoint.invalidateAll(new SwitchPoint[] {spSingleFiberUnbounded});
  }

  /**
   * Reinstall fresh {@code SwitchPoint}s plus constant-true call-site targets
   * and restore all flags, for isolated unit tests. Test-only: never used by
   * production code, which only observes monotonic invalidation. Public so
   * compiler-tree checks (which drive RTS behavior through the loader) can
   * isolate one transition per leg.
   */
  public static void resetForTests() {
    synchronized (LOCK) {
      // W13-4: standalone unit-test threads never register, so the Tier-0
      // lane starts closed on every reset (epoch quiescence by default).
      singleCarrierThread = null;
      singleCapabilityActive = true;
      noPinOrShrink = true;
      noCompactRegions = true;
      noPrompts = true;
      noAsyncThrow = true;
      singleFiberUnbounded = true;
      profilingEnabled = false;
      xcEnabled = false;
      // Slice 3: a reset restores the whole profiling slate, so one
      // check leg's live entries never leak into the next leg's
      // snapshot (the gates above already stop new recording).
      ProfReportEmitter.resetLiveCounters();
      fiberSpawnTotal = 0;
      firstDispatchedFiber = new WeakReference<>(null);
      spSingleCapability = new SwitchPoint();
      spNoPinOrShrink = new SwitchPoint();
      spNoCompactRegions = new SwitchPoint();
      spNoPrompts = new SwitchPoint();
      spNoAsyncThrow = new SwitchPoint();
      spSingleFiberUnbounded = new SwitchPoint();
      // W21-5: reinstall constant-true targets and publish JVM-wide so the
      // folded guards observe the reset era.
      MCS_SINGLE_CAPABILITY.setTarget(CONSTANT_TRUE);
      MCS_NO_PIN_OR_SHRINK.setTarget(CONSTANT_TRUE);
      MCS_NO_COMPACT_REGIONS.setTarget(CONSTANT_TRUE);
      MCS_NO_PROMPTS.setTarget(CONSTANT_TRUE);
      MCS_NO_ASYNC_THROW.setTarget(CONSTANT_TRUE);
      MCS_SINGLE_FIBER_UNBOUNDED.setTarget(CONSTANT_TRUE);
      MCS_SINGLE_CAP_NO_PIN_OR_SHRINK.setTarget(CONSTANT_TRUE);
      // W286-e15: profiling/xc gates reset to their steady-off verdict.
      MCS_PROFILING_ENABLED.setTarget(CONSTANT_FALSE);
      MCS_XC_ENABLED.setTarget(CONSTANT_FALSE);
      MutableCallSite.syncAll(
          new MutableCallSite[] {
            MCS_SINGLE_CAPABILITY,
            MCS_NO_PIN_OR_SHRINK,
            MCS_NO_COMPACT_REGIONS,
            MCS_NO_PROMPTS,
            MCS_NO_ASYNC_THROW,
            MCS_SINGLE_FIBER_UNBOUNDED,
            MCS_SINGLE_CAP_NO_PIN_OR_SHRINK,
            MCS_PROFILING_ENABLED,
            MCS_XC_ENABLED
          });
    }
  }
}
