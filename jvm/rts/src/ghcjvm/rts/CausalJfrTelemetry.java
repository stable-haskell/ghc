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
 *
 * <p>See Note [B3 Alloc-Counters Inline Budget] in {@link AllocationCharge}:
 * every hot claim gate keeps only its folded gate and the single accounting
 * step; the depth-abort emission, the tracked attribution build, unknown
 * symbol rendering, and per-entry dictionary emission live in outlined
 * helpers.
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
      String base = mod.isEmpty() ? bnd : (bnd.isEmpty() ? mod : mod.concat(".").concat(bnd));
      if (base.isEmpty()) {
        base = "cc";
      }
      return span.isEmpty() ? base : base.concat(" (").concat(span).concat(")");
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

  /**
   * Prebuilt fence target for {@link #setEnabled} (See Note [B3 Alloc-Counters Inline Budget] in {@link AllocationCharge}): the toggle
   * path allocates nothing per call.
   */
  private static final MutableCallSite[] SYNC_CAUSAL = {MCS_CAUSAL};

  /** True while causal tracking is armed. C2-folds to a constant while stable. */
  public static boolean isEnabled() {
    return isEnabledFast();
  }

  /**
   * Hot-loop predicate for the causal-tracking fast path: reads the {@code
   * MutableCallSite} invoker directly, so C2/Graal fold the guard away while
   * the target is the startup constant. Hot claim/update paths gate on this
   * instead of {@link #isEnabled()}; {@code rsp}-lowering pop paths instead
   * call {@code Fiber.truncateCausalToRsp} ungated (one field load plus one
   * predictable {@code causalCount != 0} branch) so tracking stays exact
   * when armed mid-flight and self-heals when disarmed.
   */
  public static boolean isEnabledFast() {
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
    MutableCallSite.syncAll(SYNC_CAUSAL);
    if (on) {
      ensurePeriodicDictionary();
    }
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
      ensurePeriodicDictionary();
      setEnabled(true);
    }
  }

  // ---------------------------------------------------------- dictionary

  /**
   * Registered cost-center symbols (Slice 3). INV-HEAP-002: this map holds
   * only immutable {@link String} renderings and primitive IDs — never
   * {@code Closure}, {@code Info}, {@code ClassLoader}, or heap references —
   * so it is a non-semantic administrative root and never extends a garbage
   * lifetime. Bounded by {@link #MAX_SYMBOL_ENTRIES} so long-lived {@code
   * ghcd} sessions stay strictly bounded; once full, new IDs are skipped
   * (existing entries keep resolving).
   */
  private static final ConcurrentHashMap<Long, CostCenterSymbol> SYMBOLS =
      new ConcurrentHashMap<>();

  /** Hard bound on registered symbols (long-lived session safety). */
  static final int MAX_SYMBOL_ENTRIES = 65_536;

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
    if (costCenterId == 0L || SYMBOLS.containsKey(costCenterId)) {
      return;
    }
    if (SYMBOLS.size() >= MAX_SYMBOL_ENTRIES) {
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

  /**
   * Auto-register an {@link Info} name (first registration wins). The
   * contains-check runs before any {@link CostCenterSymbol} is built, so
   * steady-state hits allocate nothing; the map itself stays bounded (see
   * {@link #SYMBOLS}).
   */
  public static void noteInfo(Info info) {
    if (info == null || info.lexicalCostCenterId == 0L) {
      return;
    }
    long id = info.lexicalCostCenterId;
    if (SYMBOLS.containsKey(id)) {
      return;
    }
    if (SYMBOLS.size() >= MAX_SYMBOL_ENTRIES) {
      return;
    }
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
      return unknownSymbol(costCenterId);
    }
    return s.display();
  }

  /**
   * Cold unknown-ID rendering, outlined (See Note [B3 Alloc-Counters Inline Budget] in {@link AllocationCharge}): keeps the string assembly off
   * the hot resolve entry.
   */
  private static String unknownSymbol(long costCenterId) {
    return "cc:".concat(Long.toUnsignedString(costCenterId));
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

  static {
    // S5: startup-armed tracking (via -Dghcjvm.jfr.causal / maxThunkDepth)
    // registers the periodic dictionary hook immediately. Guarded: on a
    // jlinked image without jdk.jfr this must not fail class init — later
    // events simply never commit there, exactly as before Slice 3.
    if (STARTUP_ENABLED) {
      try {
        ensurePeriodicDictionary();
      } catch (LinkageError | RuntimeException ignored) {
        // jdk.jfr unavailable: telemetry flags stay armed, JFR stays silent.
      }
    }
  }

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
      if (!emitOneDictionaryEntry(e.getKey(), e.getValue())) {
        return;
      }
    }
  }

  /**
   * Cold per-entry dictionary emission, outlined (See Note [B3 Alloc-Counters Inline Budget] in {@link AllocationCharge}): the event
   * allocation and field stores stay off the chunk-loop entry.
   *
   * @return {@code false} when no recording arms the event (the chunk loop
   *     stops, matching the pre-existing early return)
   */
  private static boolean emitOneDictionaryEntry(long costCenterId, CostCenterSymbol s) {
    SymbolDictionaryEvent ev = new SymbolDictionaryEvent();
    if (!ev.isEnabled()) {
      return false;
    }
    ev.costCenterId = costCenterId;
    ev.unit = s.unit();
    ev.module = s.module();
    ev.binder = s.binder();
    ev.srcSpan = s.srcSpan();
    ev.semanticHash = s.semanticHash();
    ev.commit();
    return true;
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

    /**
     * Shared untracked attribution (M2): returned whenever tracking is
     * disabled or the top frame is unattributed, so disabled/untracked
     * update paths allocate zero heap. Never mutated; {@link
     * #completeForceAttribution} treats it as a no-op.
     */
    public static final ForceAttribution UNTRACKED = new ForceAttribution(false, 0L, 0L, 0);
  }

  /**
   * Capture the attribution for the update frame on top of {@code f}. Hot
   * callers gate on {@link #isEnabledFast()} first; this method re-checks
   * and returns the {@code UNTRACKED} singleton (zero allocation) whenever
   * disabled or untracked.
   */
  public static ForceAttribution peekForceAttribution(Fiber f) {
    if (!isEnabledFast()) {
      return ForceAttribution.UNTRACKED;
    }
    if (f == null) {
      return ForceAttribution.UNTRACKED;
    }
    return peekTracked(f);
  }

  /**
   * Tracked attribution build, outlined (See Note [B3 Alloc-Counters Inline Budget] in {@link AllocationCharge}): the disabled path is only the
   * folded gate above, and this lane runs solely while tracking is armed.
   * Verdict-identical to the inlined shape (the depth-zero short-circuit
   * still skips both frame probes).
   */
  private static ForceAttribution peekTracked(Fiber f) {
    int depth = f.activeThunkUpdateDepth;
    boolean tracked = depth > 0 && f.peekCausalFrameRsp() == f.stackDepthRefs();
    if (!tracked) {
      return ForceAttribution.UNTRACKED;
    }
    return new ForceAttribution(true, f.peekCausalCallerCc(), f.peekCausalProducerCc(), depth);
  }

  /**
   * Complete one attributed return: restore the caller context (idempotent
   * with the pop's self-healing truncation) and emit the force event.
   * No-op for untracked attributions.
   */
  public static void completeForceAttribution(Fiber f, ForceAttribution attr) {
    if (f == null || attr == null || !attr.tracked) {
      return;
    }
    f.currentCostCenterId = attr.callerCc;
    emitThunkForce(attr.producerCc, attr.callerCc, attr.depth);
  }

  /** Emit one force attribution (no-op unless tracking and recording arm it). */
  public static void emitThunkForce(long producerCc, long consumerCc, int depth) {
    if (!isEnabledFast()) {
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
    if (!isEnabledFast()) {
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
   * Record a causal edge for a manually pushed {@code ThunkUpdate} frame
   * (selector drives, {@code ApStack} re-claims, test harnesses). The
   * canonical claim path checks the limit with {@link #checkPreClaimDepth}
   * before the claim CAS and records with {@link #onPostClaimPush} after it.
   */
  public static void onManualUpdatePush(Fiber f, Thunk producer) {
    if (!isEnabledFast() || f == null || producer == null) {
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
    if (!isEnabledFast() || f == null || frame != ThunkUpdate.frame()) {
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
   * Pre-claim depth check (M1), called by {@link Thunk} <em>before</em> the
   * blackhole claim CAS and before any {@code ThunkUpdate} frame is pushed.
   * ADR 0013 L3/L4: because no blackhole is ever published on the abort
   * path, no concurrent waiter can exist and no post-claim revert is needed.
   *
   * <p>When disabled this folds to a single guard returning {@link
   * Abi#CONTINUE}. When enabled it first self-heals stale causal entries
   * (drops entries whose frame {@code rsp} exceeds the live top, so a stale
   * entry can never false-positive), then aborts when {@code
   * activeThunkUpdateDepth + 1} exceeds the armed positive limit: emits the
   * space-leak event (plus the periodic dictionary hook) and raises a
   * deterministic {@link HsException#SPACE_LEAK} whose unwind reverts every
   * enclosing update frame, keeping every thunk cleanly re-forceable.
   *
   * @return {@link Abi#CONTINUE} normally, or the raise status on abort
   */
  public static int checkPreClaimDepth(Fiber f, Thunk thunk) {
    if (!isEnabledFast() || f == null) {
      return Abi.CONTINUE;
    }
    int max = maxAllowedThunkDepth;
    // W313: a saturated depth must abort fail-closed, not wrap to a negative
    // depthAfter that slips under the limit (and must not reach the causal
    // truncate below, whose slot index would itself overflow).
    if (max > 0 && f.activeThunkUpdateDepth == Integer.MAX_VALUE) {
      return abortDepthExceeded(f, thunk, Integer.MAX_VALUE, max);
    }
    // S3 self-heal before measuring: stale entries above the live top must
    // not inflate the depth.
    f.truncateCausalToRsp(f.stackDepthRefs());
    long depthAfter = (long) f.activeThunkUpdateDepth + 1L;
    if (max > 0 && depthAfter > max) {
      return abortDepthExceeded(
          f, thunk, depthAfter > Integer.MAX_VALUE ? Integer.MAX_VALUE : (int) depthAfter, max);
    }
    return Abi.CONTINUE;
  }

  /**
   * Cold depth-abort emission, outlined (See Note [B3 Alloc-Counters Inline Budget] in {@link AllocationCharge}): the symbol registration,
   * periodic hook, leak event, and raise stay off the hot claim gate.
   * Entry order and payloads are unchanged.
   */
  private static int abortDepthExceeded(Fiber f, Thunk thunk, int depthAfter, int max) {
    Info info = thunk == null ? null : thunk.info;
    long producer = info == null ? 0L : info.lexicalCostCenterId;
    long caller = f.currentCostCenterId;
    noteInfo(info);
    ensurePeriodicDictionary();
    emitSpaceLeak(producer, caller, depthAfter, max);
    return f.raise(HsException.spaceLeak(resolveSymbol(producer)));
  }

  /**
   * Post-claim attribution (M1), called by {@link Thunk} once the claim CAS
   * has won and {@code [thunk, ThunkUpdate.FRAME]} are pushed. Records {@code
   * (callerCc, producerCc)} at the frame's post-push {@code rsp} and points
   * the fiber at the producer. No abort return path: the limit was already
   * enforced by {@link #checkPreClaimDepth} before the claim.
   */
  public static void onPostClaimPush(Fiber f, Thunk thunk) {
    if (!isEnabledFast() || f == null || thunk == null) {
      return;
    }
    Info info = thunk.info;
    long producer = info == null ? 0L : info.lexicalCostCenterId;
    noteInfo(info);
    f.pushCausalFrame(f.currentCostCenterId, producer);
  }
}
