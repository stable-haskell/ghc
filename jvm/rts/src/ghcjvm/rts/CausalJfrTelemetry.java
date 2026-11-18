// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MutableCallSite;
import java.util.Map;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.atomic.AtomicBoolean;

import jdk.jfr.FlightRecorder;

/**
 * Causal laziness telemetry gate and JFR emitters (Slice 3).
 *
 * <p>Zero-overhead-when-disabled gate: {@link #isEnabled} reads a {@code
 * private static final MutableCallSite} dynamic invoker initialized to a
 * constant target, the exact same C2 constant-folding pattern as {@link
 * RtsSwitchPoints}. While the target is the startup constant, HotSpot C2
 * folds the guard to zero instructions on hot claim paths; {@link
 * #setEnabled} / {@link #setMaxAllowedThunkDepth} swap the target (plus a
 * {@link MutableCallSite#syncAll} fence) so {@code ghcd} hot verification
 * sessions and in-process tests can toggle tracking at runtime.
 *
 * <p>Enabled at startup by {@code -Dghcjvm.jfr.causal=true} or {@code
 * -Dghcjvm.jfr.maxThunkDepth=<K>} with {@code K > 0} (which also sets the
 * limit). Otherwise tracking stays off until toggled at runtime.
 *
 * <p>Tracking state lives on {@link Fiber} ({@code currentCostCenterId},
 * {@code activeThunkUpdateDepth}, and the lazily allocated parallel causal
 * arrays); this class only gates, emits, and resolves symbols. {@code 0L}
 * is the synthetic cost center (runtime-internal frames); it is never
 * registered in the dictionary and formats as {@code <synthetic>}.
 */
public final class CausalJfrTelemetry {
  private CausalJfrTelemetry() {}

  /** Human symbol for one cost center. */
  public record CostCenterSymbol(
      String unit, String module, String binder, String srcSpan, String semanticHash) {
    /** Human rendering: {@code Module.binder (file:line)}. */
    public String display() {
      String mod = module == null ? "" : module;
      String bnd = binder == null ? "" : binder;
      String span = srcSpan == null ? "" : srcSpan;
      String base = mod.isEmpty() ? bnd : (bnd.isEmpty() ? mod : mod + "." + bnd);
      if (base.isEmpty()) {
        base = "cc";
      }
      return span.isEmpty() ? base : base + " (" + span + ")";
    }
  }

  private static int startupMaxDepth() {
    try {
      return Math.max(0, Integer.getInteger("ghcjvm.jfr.maxThunkDepth", 0));
    } catch (SecurityException | NumberFormatException e) {
      return 0;
    }
  }

  private static boolean startupEnabled() {
    try {
      if (Boolean.getBoolean("ghcjvm.jfr.causal")) {
        return true;
      }
    } catch (SecurityException e) {
      // Fall through to the depth flag.
    }
    return startupMaxDepth() > 0;
  }

  private static final boolean STARTUP_ENABLED = startupEnabled();

  private static volatile boolean enabled = STARTUP_ENABLED;

  private static volatile int maxAllowedThunkDepth = startupMaxDepth();

  /**
   * C2-folded gate (same pattern as {@link RtsSwitchPoints}): a {@code
   * static final} call site plus its {@code static final} dynamic invoker,
   * initialized to the startup constant. Hot callers gate on {@code
   * INVOKER_CAUSAL.invokeExact()}; while the target is constant, C2 folds
   * the guard away. Toggled both ways by {@link #setEnabled}.
   */
  private static final MutableCallSite MCS_CAUSAL =
      new MutableCallSite(MethodHandles.constant(boolean.class, STARTUP_ENABLED));

  private static final MethodHandle INVOKER_CAUSAL = MCS_CAUSAL.dynamicInvoker();

  /** True while causal tracking is armed. C2-folds to a constant while stable. */
  public static boolean isEnabled() {
    try {
      return (boolean) INVOKER_CAUSAL.invokeExact();
    } catch (Throwable t) {
      return enabled;
    }
  }

  /** Hot-loop predicate for the causal-tracking fast path. */
  public static MethodHandle mhCausal() {
    return INVOKER_CAUSAL;
  }

  /**
   * Arm or disarm causal tracking at runtime (idempotent). Swaps the
   * call-site target to the matching constant and fences JVM-wide before
   * returning, so no thread observes the fast path afterwards.
   */
  public static synchronized void setEnabled(boolean on) {
    if (enabled == on) {
      return;
    }
    enabled = on;
    MCS_CAUSAL.setTarget(MethodHandles.constant(boolean.class, on));
    MutableCallSite.syncAll(new MutableCallSite[] {MCS_CAUSAL});
  }

  /** Current nesting limit; {@code 0} means unbounded. */
  public static int getMaxAllowedThunkDepth() {
    return maxAllowedThunkDepth;
  }

  /**
   * Set the nesting limit at runtime. A positive limit also arms tracking
   * (mirroring the startup {@code maxThunkDepth} flag); {@code 0} removes
   * the limit without disarming. Negative values clamp to {@code 0}.
   */
  public static void setMaxAllowedThunkDepth(int maxDepth) {
    int clamped = Math.max(0, maxDepth);
    maxAllowedThunkDepth = clamped;
    if (clamped > 0) {
      setEnabled(true);
    }
  }

  // ---------------------------------------------------------- dictionary

  private static final ConcurrentHashMap<Long, CostCenterSymbol> SYMBOLS =
      new ConcurrentHashMap<>();

  private static String emptyToNull(String s) {
    return s == null ? "" : s;
  }

  /**
   * Register (or replace) the human symbol for a cost-center ID. Synthetic
   * {@code 0L} is ignored: it never enters the dictionary.
   */
  public static void registerSymbol(
      long costCenterId,
      String unit,
      String module,
      String binder,
      String srcSpan,
      String semanticHash) {
    if (costCenterId == 0L) {
      return;
    }
    SYMBOLS.put(
        costCenterId,
        new CostCenterSymbol(
            emptyToNull(unit),
            emptyToNull(module),
            emptyToNull(binder),
            emptyToNull(srcSpan),
            emptyToNull(semanticHash)));
  }

  /** Auto-register an {@link Info} name (first registration wins). */
  public static void noteInfo(Info info) {
    if (info == null || info.lexicalCostCenterId == 0L) {
      return;
    }
    long id = info.lexicalCostCenterId;
    String name = info.name == null ? "" : info.name;
    SYMBOLS.putIfAbsent(id, new CostCenterSymbol("", "", name, "", ""));
  }

  /** Resolve a cost-center ID to its human symbol, or a stable fallback. */
  public static String resolveSymbol(long costCenterId) {
    if (costCenterId == 0L) {
      return "<synthetic>";
    }
    CostCenterSymbol s = SYMBOLS.get(costCenterId);
    if (s == null) {
      return "cc:" + Long.toUnsignedString(costCenterId);
    }
    return s.display();
  }

  /** Number of registered cost centers (test introspection). */
  static int registeredSymbolCount() {
    return SYMBOLS.size();
  }

  /** Drop all registrations (test isolation). */
  static void clearSymbolsForTest() {
    SYMBOLS.clear();
  }

  private static final AtomicBoolean PERIODIC_REGISTERED = new AtomicBoolean(false);

  /**
   * Register the once-per-chunk dictionary flush with {@link
   * FlightRecorder} (idempotent). Safe to call with no recording active;
   * the hook fires for future recordings that enable {@code
   * ghcjvm.SymbolDictionary}.
   */
  public static void ensurePeriodicDictionary() {
    if (PERIODIC_REGISTERED.compareAndSet(false, true)) {
      FlightRecorder.addPeriodicEvent(
          SymbolDictionaryEvent.class, CausalJfrTelemetry::emitSymbolDictionaryChunk);
    }
  }

  /** Emit one dictionary entry per registered cost center (chunk hook). */
  public static void emitSymbolDictionaryChunk() {
    if (SYMBOLS.isEmpty()) {
      return;
    }
    for (Map.Entry<Long, CostCenterSymbol> e : SYMBOLS.entrySet()) {
      SymbolDictionaryEvent ev = new SymbolDictionaryEvent();
      if (!ev.isEnabled()) {
        return;
      }
      CostCenterSymbol s = e.getValue();
      ev.costCenterId = e.getKey();
      ev.unit = s.unit();
      ev.module = s.module();
      ev.binder = s.binder();
      ev.srcSpan = s.srcSpan();
      ev.semanticHash = s.semanticHash();
      ev.commit();
    }
  }

  // ------------------------------------------------------------- emitters

  /**
   * Attribution snapshot for the {@code ThunkUpdate} frame currently on
   * top of {@code f}. Both completion paths ( {@link ThunkUpdate#run} and
   * the {@code FAST_RUNTIME} update-collapse loop) capture one of these
   * <em>before</em> popping the frame, then restore the caller and emit
   * afterwards. {@code tracked} is false when tracking is off, the causal
   * stack is empty, or the top entry does not name this exact frame
   * (tracking armed mid-flight): untracked returns must neither emit nor
   * disturb the older context.
   */
  public static final class ForceAttribution {
    /** Whether this return carries a causal edge. */
    public final boolean tracked;

    /** Forcing caller of the completing frame. */
    public final long callerCc;

    /** Producer (updatee) of the completing frame. */
    public final long producerCc;

    /** Live nesting depth at force time. */
    public final int depth;

    ForceAttribution(boolean tracked, long callerCc, long producerCc, int depth) {
      this.tracked = tracked;
      this.callerCc = callerCc;
      this.producerCc = producerCc;
      this.depth = depth;
    }
  }

  /** Capture the attribution for the update frame on top of {@code f}. */
  public static ForceAttribution peekForceAttribution(Fiber f) {
    if (!isEnabled() || f == null) {
      return new ForceAttribution(false, 0L, 0L, 0);
    }
    int depth = f.activeThunkUpdateDepth;
    boolean tracked = depth > 0 && f.peekCausalFrameRsp() == f.stackDepthRefs();
    if (!tracked) {
      return new ForceAttribution(false, 0L, 0L, 0);
    }
    return new ForceAttribution(true, f.peekCausalCallerCc(), f.peekCausalProducerCc(), depth);
  }

  /**
   * Complete one attributed return: restore the caller context (idempotent
   * with the pop's self-healing truncation) and emit the force event.
   * No-op for untracked attributions.
   */
  public static void completeForceAttribution(Fiber f, ForceAttribution attr) {
    if (attr == null || !attr.tracked) {
      return;
    }
    f.currentCostCenterId = attr.callerCc;
    emitThunkForce(attr.producerCc, attr.callerCc, attr.depth);
  }

  /** Emit one force attribution (no-op unless tracking and recording arm it). */
  public static void emitThunkForce(long producerCc, long consumerCc, int depth) {
    if (!isEnabled()) {
      return;
    }
    ThunkForceEvent ev = new ThunkForceEvent();
    if (!ev.isEnabled()) {
      return;
    }
    ev.producerCostCenterId = producerCc;
    ev.consumerCostCenterId = consumerCc;
    ev.depth = depth;
    ev.commit();
  }

  /** Emit one space-leak report (no-op unless tracking and recording arm it). */
  public static void emitSpaceLeak(long producerCc, long consumerCc, int depth, int maxDepth) {
    if (!isEnabled()) {
      return;
    }
    SpaceLeakDetectedEvent ev = new SpaceLeakDetectedEvent();
    if (!ev.isEnabled()) {
      return;
    }
    ev.producerCostCenterId = producerCc;
    ev.consumerCostCenterId = consumerCc;
    ev.depth = depth;
    ev.maxAllowedDepth = maxDepth;
    ev.producerSymbol = resolveSymbol(producerCc);
    ev.consumerSymbol = resolveSymbol(consumerCc);
    ev.commit();
  }

  // ----------------------------------------------------------- claim paths

  /**
   * Establish a function-entry consumer context: when tracking is armed
   * and the descriptor carries a real ID, later claims attribute to it
   * until the next entry, claim, or unwind restore. Synthetic frames
   * ({@code 0L}) never disturb the current context.
   */
  public static void onFunctionEnter(Fiber f, Info fn) {
    if (!isEnabled() || f == null || fn == null || fn.lexicalCostCenterId == 0L) {
      return;
    }
    noteInfo(fn);
    f.currentCostCenterId = fn.lexicalCostCenterId;
  }

  /**
   * Record a causal edge for a manually pushed {@code ThunkUpdate} frame
   * (selector drives, {@code ApStack} re-claims, test harnesses). The
   * canonical claim path uses {@link #onThunkClaim} instead, which also
   * enforces the space-leak limit.
   */
  public static void onManualUpdatePush(Fiber f, Thunk producer) {
    if (!isEnabled() || f == null || producer == null) {
      return;
    }
    Info info = producer.info;
    long id = info == null ? 0L : info.lexicalCostCenterId;
    noteInfo(info);
    f.pushCausalFrame(f.currentCostCenterId, id);
  }

  /**
   * Re-attach a causal edge for one restored {@code ThunkUpdate} frame
   * (continuation / {@code ApStack} resume paths that reinstall update
   * frames). The caller is the resuming context; the producer is read off
   * the frame's updatee slot.
   */
  public static void onFrameRestored(Fiber f, Info frame, Object updatee) {
    if (!isEnabled() || f == null || frame != ThunkUpdate.frame()) {
      return;
    }
    long id = 0L;
    if (updatee instanceof Thunk thunk && thunk.info != null) {
      id = thunk.info.lexicalCostCenterId;
      noteInfo(thunk.info);
    }
    f.pushCausalFrame(f.currentCostCenterId, id);
  }

  /**
   * Canonical claim hook, called by {@link Thunk} right after it pushes
   * {@code [thunk, ThunkUpdate.FRAME]}. Records {@code (callerCc,
   * producerCc)} at the frame's post-push {@code rsp}, points the fiber
   * at the producer, and — when a positive limit is armed and the new
   * depth exceeds it — reverts the claim, drops the frame, emits the
   * space-leak event, and raises a deterministic {@link
   * HsException#SPACE_LEAK} (the thunk stays cleanly re-forceable, never
   * a wedged blackhole).
   *
   * @return {@link Abi#CONTINUE} normally, or the raise status on abort
   */
  public static int onThunkClaim(Fiber f, Thunk thunk) {
    if (!isEnabled()) {
      return Abi.CONTINUE;
    }
    Info info = thunk.info;
    long producer = info == null ? 0L : info.lexicalCostCenterId;
    noteInfo(info);
    long caller = f.currentCostCenterId;
    int depthAfter = f.activeThunkUpdateDepth + 1;
    int max = maxAllowedThunkDepth;
    if (max > 0 && depthAfter > max) {
      f.popThunkUpdatee();
      thunk.revertBlackhole();
      emitSpaceLeak(producer, caller, depthAfter, max);
      return f.raise(new HsException(HsException.SPACE_LEAK, resolveSymbol(producer)));
    }
    f.pushCausalFrame(caller, producer);
    return Abi.CONTINUE;
  }
}
