// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.CallSite;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.lang.invoke.MutableCallSite;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Set;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.ConcurrentLinkedQueue;
import java.util.concurrent.CopyOnWriteArrayList;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicInteger;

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
 *
 * <p>Wave 41 v2 (PRD section 7) extends this bootstrap with JIT-adaptive
 * optimistic {@code let} evaluation; see Note [SpeculativeEvalBootstrap v2
 * Fault-Reverting Optimistic Eval] below. The v2 path resolves the
 * caller's compiler-emitted static helpers {@code b<siteId>$specFast} /
 * {@code b<siteId>$specLazy} through the trusted lookup and starts every
 * site at a consumption-sampling {@code warmupProbe} target. Sites whose
 * host class carries no such helpers fall through to the Wave 32E path
 * above, unchanged.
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
   * <p>Wave 41 v2: the call-site type may be any signature returning
   * {@code Object} (the general capture signatures {@code
   * (LFiber;J...;LObject;...)Object} the compiler emits for optimistic
   * {@code let} sites). When the caller's class carries the matching
   * static helpers {@code b<slot>$specFast} / {@code b<slot>$specLazy},
   * the returned call site is a v2 site starting at {@code warmupProbe}
   * (see the Note below). Otherwise the site falls through to the Wave 32E
   * path, which still requires exactly {@code ()Object}.
   *
   * @param lookup the guest lookup (v2 resolves the helpers through this
   *     trusted lookup; the site state lives in this class, never in guest
   *     reach)
   * @param name the {@code invokedynamic} name ( informational only)
   * @param type the call-site type; the return must be {@code Object}
   * @param slot the dense speculation slot / site id
   * @return the slot's fault-reverting {@code MutableCallSite}
   */
  public static CallSite bootstrap(
      MethodHandles.Lookup lookup, String name, MethodType type, int slot) {
    if (type == null || type.returnType() != Object.class) {
      throw bootstrapReturnFail(type);
    }
    // WO-W41-07-GATE: the v2 optimistic-eval fast path links only when the
    // process opted in (see OPTIMISTIC_EVAL_V2 below). Gate-off keeps the
    // exact Wave 32E behavior with one folded branch of overhead.
    MethodHandle[] v2 = OPTIMISTIC_EVAL_V2 ? resolveV2(lookup, slot, type) : null;
    if (v2 != null) {
      return callSiteForV2(lookup.lookupClass(), slot, type, v2[0], v2[1]);
    }
    if (!CALLSITE_TYPE.equals(type)) {
      throw bootstrapArityFail(type);
    }
    try {
      return SpeculationProfiler.callSiteForSlot(slot);
    } catch (IllegalArgumentException | IllegalStateException e) {
      throw unknownSlotFail(slot, e);
    }
  }

  /**
   * Resolve the v2 static helpers for one site, or null when the caller's
   * class carries no such pair (the caller then takes the Wave 32E path).
   * A half-present pair (fast without lazy, or an inaccessible helper) is
   * fail-closed: null here routes to the Wave 32E path, which rejects the
   * unknown slot instead of linking a one-armed site.
   */
  private static MethodHandle[] resolveV2(
      MethodHandles.Lookup lookup, int slot, MethodType type) {
    Class<?> host = lookup.lookupClass();
    try {
      MethodHandle fast = lookup.findStatic(host, "b" + slot + "$specFast", type);
      MethodHandle lazy = lookup.findStatic(host, "b" + slot + "$specLazy", type);
      return new MethodHandle[] {fast, lazy};
    } catch (ReflectiveOperationException e) {
      return null;
    } catch (SecurityException e) {
      throw siteAccessFail(slot, e);
    }
  }

  // ------------------------------------------------- v2 optimistic eval
  //
  // Note [SpeculativeEvalBootstrap v2 Fault-Reverting Optimistic Eval]
  //
  // Wave 41 iso-w41-07 (PRD section 7): JIT-adaptive optimistic `let`
  // evaluation. A dynamic middle class of `let x = rhs` sites is pure but
  // not *statically* total (guarded div, case on not-yet-proven input,
  // bounded loops); the compiler admits them with
  // ghcjvm.compiler.OptimisticEval#classifyV2 and emits each as
  // `invokedynamic` with one CONSTANT_Integer siteId argument.
  // See Note [OptimisticEval v2 Dynamic-Remainder Analysis].
  // The bootstrap resolves the
  // caller's `b<siteId>$specFast` (bounded eager path, at most
  // EAGER_BUDGET steps) and `b<siteId>$specLazy` (the exact unevaluated
  // `Thunk` factory) and parks the site at `warmupProbe`.
  //
  // Sampler: the first WARMUP_PROBE_SAMPLES (N = 16) calls allocate the
  // lazy value through `$specLazy` and wrap it in a ProbeBox (allocated++
  // on creation, forced++ on first consumeProbe). At sample 16 the single
  // decideOnce winner commits: forced >= WARMUP_FORCE_MIN (14) with zero
  // aborts flips the target to `eagerBounded`; anything else flips
  // permanently to `lazyAlloc` (zero wasted work). Post-commit, a fast
  // site flips permanently lazy the moment cumulative aborts/evals
  // exceeds ABORT_FLIP_NUM/ABORT_FLIP_DEN (2%), and the emitter may route
  // one guarded re-probe per REPROBE_PERIOD evals (reprobeDue); a lazy
  // site never leaves. At most two flips per site per run, never
  // oscillating (the explicit anti-iso-08 property).
  //
  // Strict safety invariants:
  // (C-11) specFast must never claim or enter an outer unevaluated
  // `Thunk`: every adapter funnels reference captures through
  // peekOrAbort, which peeks settled `Con`s read-only via
  // Thunk.unwrapIfCon (zero mutation of UNEVAL/blackhole/ApStack/raise
  // states) and throws SpeculativeAbort on any remaining `Thunk`. No
  // blackhole mutation, no sharing corruption, no `noDuplicate#` breach
  // (an aborted-then-discarded run leaks no effects: the static pre-check
  // already bans RealWorld#/mutable-state/FFI primops).
  // (C-12) on ANY abort (exception, div-by-zero, fuel exhaustion,
  // outer-thunk encounter, poll-flag trip) the fallback ONLY allocates
  // the unevaluated `Thunk` via `$specLazy` and returns it WITHOUT
  // entering: `const 42 (1 `div` 0) == 42` holds because the dropped
  // thunk is never forced. Fatal `Error`s (notably OutOfMemoryError)
  // propagate, never masked.
  //
  // Linkage and batching (M-05): every transition enqueues its call site
  // on a lock-free ring; MutableCallSite.syncAll runs ONLY over a drained
  // batch at capability yield (or every SYNC_FLUSH_INTERVAL flips), never
  // per site, so flips never trigger a per-site VM_Deoptimize storm.
  // Delayed visibility between the semantically identical
  // warmupProbe/eagerBounded/lazyAlloc targets is 100% sound.
  //
  // Ordering: site state is an AtomicInteger CAS (single decider);
  // counters are atomics; setTarget (release) precedes enqueue; the
  // drained syncAll batch carries code-cache visibility. Steady state is
  // one indy to a direct handle: zero sampler branches in C2.
  //
  // Gate (WO-W41-07-GATE): v2 sites link only when the process opted in
  // via `-Dghcjvm.codegen.optimisticEvalV2=true` (see
  // {@link #OPTIMISTIC_EVAL_V2}), the Codegen-side half of the
  // `-foptimistic-eval-v2` frontend flag. Gate-off (the default until the
  // A/B proves it) skips v2 resolution in {@link #bootstrap} and keeps the
  // exact Wave 32E behavior with one JIT-folded branch of overhead.
  // Per-process immutable config, never a mutable static. Guest-class
  // admission of general capture signatures in Loader.check stays
  // `()Object`-gated until the Loader-owning slice extends it; the
  // bootstrap half below is link-ready.

  /**
   * Wave 41 v2 opt-in kill switch
   * ({@code -Dghcjvm.codegen.optimisticEvalV2=true}, default {@code false}
   * until the A/B proves it). Resolved once per process; every entry below
   * reads this {@code static final} first for zero disabled-path overhead:
   * the JIT folds the disabled branch away. See Note
   * [SpeculativeEvalBootstrap v2 Fault-Reverting Optimistic Eval].
   */
  static final boolean OPTIMISTIC_EVAL_V2 =
      Boolean.getBoolean("ghcjvm.codegen.optimisticEvalV2");

  /** True when the Wave 41 v2 optimistic-eval fast path was opted in at process start. */
  public static boolean optimisticEvalV2Enabled() {
    return OPTIMISTIC_EVAL_V2;
  }

  /** Wave 41 v2: warmup consumption samples before a site decides. */
  public static final int WARMUP_PROBE_SAMPLES = 16;

  /** Wave 41 v2: minimum forced probes (of 16) to commit to fast. */
  public static final int WARMUP_FORCE_MIN = 14;

  /** Wave 41 v2: bounded eager steps before a fast evaluation bounces. */
  public static final int EAGER_BUDGET = 16;

  /** Wave 41 v2: abort-ceiling numerator (aborts/evals above 1/50 flips). */
  public static final int ABORT_FLIP_NUM = 1;

  /** Wave 41 v2: abort-ceiling denominator. */
  public static final int ABORT_FLIP_DEN = 50;

  /** Wave 41 v2: emitter-driven re-probe period (in evals). */
  public static final int REPROBE_PERIOD = 1024;

  /**
   * Wave 41 v2: a drained batch flushes at capability yield, or
   * automatically every this many enqueued flips.
   */
  public static final int SYNC_FLUSH_INTERVAL = 64;

  /** Wave 41 v2 site state: sampling consumption (initial). */
  public static final int ST_WARMUP = 0;

  /** Wave 41 v2 site state: committed to bounded eager evaluation. */
  public static final int ST_FAST = 1;

  /** Wave 41 v2 site state: permanently reverted to lazy allocation. */
  public static final int ST_LAZY = 2;

  /**
   * Wave 41 v2 consumption probe: the lazy value allocated during warmup
   * plus its first-consumption latch. The payload is the exact
   * unevaluated value `$specLazy` returned (never entered by the
   * sampler); downstream code observes it through {@link #consumeProbe}.
   */
  public static final class ProbeBox {
    final int slot;
    final Object payload;
    final AtomicBoolean consumed = new AtomicBoolean();

    ProbeBox(int slot, Object payload) {
      this.slot = slot;
      this.payload = payload;
    }

    /** The wrapped lazy value (still unevaluated as allocated). */
    public Object payload() {
      return payload;
    }
  }

  /** Wave 41 v2 per-site state (one decider, set-target at most twice). */
  private static final class V2Site {
    final String key;
    final MethodHandle specFast;
    final MethodHandle specLazy;
    final MutableCallSite callSite;
    final MethodHandle fastTarget;
    final MethodHandle lazyTarget;
    final AtomicInteger allocated = new AtomicInteger();
    final AtomicInteger forced = new AtomicInteger();
    final AtomicInteger aborts = new AtomicInteger();
    final AtomicInteger evals = new AtomicInteger();
    final AtomicInteger outerThunkAborts = new AtomicInteger();
    final AtomicInteger targetChanges = new AtomicInteger();
    final AtomicInteger state = new AtomicInteger(ST_WARMUP);

    V2Site(String key, MethodHandle specFast, MethodHandle specLazy,
        MutableCallSite callSite, MethodHandle fastTarget, MethodHandle lazyTarget) {
      this.key = key;
      this.specFast = specFast;
      this.specLazy = specLazy;
      this.callSite = callSite;
      this.fastTarget = fastTarget;
      this.lazyTarget = lazyTarget;
    }
  }

  /** Wave 41 v2 observable per-site counters, for tests and reports. */
  public record V2Stats(int state, int allocated, int forced, int aborts,
      int evals, int outerThunkAborts, int targetChanges) {}

  private static final ConcurrentHashMap<String, V2Site> V2_SITES = new ConcurrentHashMap<>();
  private static final List<V2Site> V2_BY_INDEX = new CopyOnWriteArrayList<>();

  private static final MethodHandle WARMUP_PROBE;
  private static final MethodHandle EAGER_BOUNDED;
  private static final MethodHandle LAZY_ALLOC;

  static {
    try {
      MethodHandles.Lookup lookup = MethodHandles.lookup();
      WARMUP_PROBE = lookup.findStatic(SpeculativeEvalBootstrap.class, "warmupProbe",
          MethodType.methodType(Object.class, int.class, Object[].class));
      EAGER_BOUNDED = lookup.findStatic(SpeculativeEvalBootstrap.class, "eagerBounded",
          MethodType.methodType(Object.class, int.class, Object[].class));
      LAZY_ALLOC = lookup.findStatic(SpeculativeEvalBootstrap.class, "lazyAlloc",
          MethodType.methodType(Object.class, int.class, Object[].class));
    } catch (ReflectiveOperationException e) {
      throw new ExceptionInInitializerError(e);
    }
  }

  /**
   * Wave 41 v2 lock-free sync ring (M-05): flipped call sites enqueue
   * here; {@link MutableCallSite#syncAll} runs only over a drained batch
   * (never per site).
   */
  private static final ConcurrentLinkedQueue<MutableCallSite> SYNC_QUEUE =
      new ConcurrentLinkedQueue<>();
  private static final AtomicInteger PENDING_SYNCS = new AtomicInteger();
  private static final AtomicInteger SYNC_BATCHES = new AtomicInteger();

  /** Wave 41 v2: enqueue one flipped call site for batched visibility. */
  static void enqueueSync(MutableCallSite callSite) {
    // Count before publishing: a concurrent flush can only poll an
    // entry whose credit is already recorded, so the pending count
    // can never dip below the queue contents (or go negative).
    if (PENDING_SYNCS.incrementAndGet() % SYNC_FLUSH_INTERVAL == 0) {
      SYNC_QUEUE.add(callSite);
      flushSyncBatch();
      return;
    }
    SYNC_QUEUE.add(callSite);
  }

  /**
   * Wave 41 v2: drain the sync ring through a single
   * {@code MutableCallSite.syncAll} batch (capability-yield hook).
   *
   * @return the number of call sites flushed.
   */
  public static int flushSyncBatch() {
    MutableCallSite first = SYNC_QUEUE.poll();
    if (first == null) {
      return 0;
    }
    MutableCallSite second = SYNC_QUEUE.poll();
    if (second == null) {
      // W293 single-flip fast lane: one exact array, no set allocation.
      // The common capability-yield flush carries a lone flipped site.
      PENDING_SYNCS.decrementAndGet();
      MutableCallSite.syncAll(new MutableCallSite[] {first});
      SYNC_BATCHES.incrementAndGet();
      return 1;
    }
    // One site can be enqueued twice (warmup decision, then abort flip)
    // before any flush; the batch dedupes it, but the pending count was
    // credited per enqueue, so settle by the POLLED count, not the
    // deduped batch size -- otherwise the count leaks positive forever.
    int polled = 2;
    LinkedHashSet<MutableCallSite> batch = new LinkedHashSet<>();
    batch.add(first);
    batch.add(second);
    MutableCallSite next;
    while ((next = SYNC_QUEUE.poll()) != null) {
      polled++;
      batch.add(next);
    }
    PENDING_SYNCS.addAndGet(-polled);
    MutableCallSite.syncAll(batch.toArray(new MutableCallSite[0]));
    SYNC_BATCHES.incrementAndGet();
    return batch.size();
  }

  /** Wave 41 v2: sync batches flushed so far (batching observability). */
  public static int syncBatches() {
    return SYNC_BATCHES.get();
  }

  /** Wave 41 v2: emitter-driven re-probe hook (one guarded probe per period). */
  public static boolean reprobeDue(long evals) {
    return evals > 0 && evals % REPROBE_PERIOD == 0;
  }

  /**
   * Wave 41 v2: peek one capture for the eager path (C-11).
   *
   * <p>W289 (See Note [W289 Fused Scalar Publish-Enter and Settled-Con
   * Peek] in Thunk): a {@link Thunk} capture takes the one-poll
   * {@link Thunk#settledConPeek} fast check — one slot read decoded
   * locally (Con payload, settled PrimResult box, evaluated ThunkW1
   * box) instead of the full {@code unwrapIfCon} chase — with the chain
   * walk consulted only on a Thunk-valued first hop. Verdicts match the
   * old {@code unwrapIfCon instanceof Con} test on every shape except
   * an evaluated {@code ThunkW1}, which now peeks its settled box
   * read-only (C-11: settled values only, zero mutation) instead of
   * aborting to the lazy fallback. Unevaluated, black-holed, raised,
   * and suspension payloads still abort exactly as before.
   */
  public static Object peekOrAbort(Object x) {
    if (x instanceof Thunk t) {
      Object settled = Thunk.settledConPeek(t);
      if (settled != null) {
        return settled;
      }
      throw new SpeculationProfiler.SpeculativeAbort("<outer-thunk>");
    }
    return x;
  }

  /**
   * Wave 41 v2: peek every capture; any outer thunk aborts (C-11).
   * See Note [B3 Hot-Path Bytecode Budget] in {@link CombinatorSpecializer}:
   * the common all-evaluated shape returns the caller's array untouched
   * (zero copy, zero allocation).
   *
   * <p>W289 single-pass fusion (See Note [W289 Fused Scalar
   * Publish-Enter and Settled-Con Peek] in Thunk): the old shape scanned
   * for the first {@link Thunk}, then re-scanned from index 0 through
   * {@link #peekOrAbort} on the copy path. The fused scan copies the
   * (necessarily non-Thunk, identity-peeked) prefix with one arraycopy
   * at the first thunk and peeks only from there onward, so each
   * capture is examined once. Verdicts are identical: the first outer
   * thunk aborts with the same {@link
   * SpeculationProfiler.SpeculativeAbort}, clean captures unwrap to
   * the same values, and the caller's array is never mutated (the
   * prefix copy lands in the fresh output array).
   */
  static Object[] peekAll(Object[] args) {
    int len = args.length;
    for (int i = 0; i < len; i++) {
      if (args[i] instanceof Thunk) {
        // See Note [W290 Fused Enter Claim and Settled-Peek Chain] in
        // Thunk: poll the single-carrier lane once for the whole array
        // (non-Thunk captures before i never poll, exactly as before)
        // and peek every remaining capture on that lane — one poll
        // total instead of one per Thunk capture. Verdicts, the
        // prefix arraycopy, and the first-abort throw are unchanged.
        // W293: the tail loop inlines the lane peek (non-Thunk captures
        // copy through with no call) instead of delegating per element
        // to peekOrAbortLane; that helper remains for its other callers.
        boolean fast = RtsSwitchPoints.isSingleCarrierFast();
        Object[] out = new Object[len];
        System.arraycopy(args, 0, out, 0, i);
        for (int j = i; j < len; j++) {
          Object x = args[j];
          if (x instanceof Thunk t) {
            Object settled = Thunk.settledConPeekLane(t, fast);
            if (settled == null) {
              throw new SpeculationProfiler.SpeculativeAbort("<outer-thunk>");
            }
            out[j] = settled;
          } else {
            out[j] = x;
          }
        }
        return out;
      }
    }
    return args;
  }

  /**
   * Lane-supplied twin of {@link #peekOrAbort} (See Note [W290 Fused
   * Enter Claim and Settled-Peek Chain] in Thunk): a {@link Thunk}
   * capture peeks via {@link Thunk#settledConPeekLane} on the caller's
   * one lane poll (one plain read on the fast lane, one {@code
   * getAcquire} otherwise, INV-RTS-004 unchanged) and aborts
   * identically when unsettled; every other capture rides through
   * untouched, exactly as {@link #peekOrAbort}.
   */
  static Object peekOrAbortLane(Object x, boolean fast) {
    if (x instanceof Thunk t) {
      Object settled = Thunk.settledConPeekLane(t, fast);
      if (settled != null) {
        return settled;
      }
      throw new SpeculationProfiler.SpeculativeAbort("<outer-thunk>");
    }
    return x;
  }

  /**
   * Wave 41 v2 warmup target: allocate the lazy value (never enter it),
   * wrap it in a {@link ProbeBox} for consumption sampling, and let the
   * single {@code decideOnce} winner commit at sample 16. Post-decision
   * in-flight calls route to the committed target (semantically
   * identical). A throwing lazy factory is fail-loud: the fault is
   * counted, then rethrown.
   */
  static Object warmupProbe(int slot, Object[] args) throws Throwable {
    V2Site s = V2_BY_INDEX.get(slot);
    int st = s.state.get();
    if (st == ST_FAST) {
      return eagerBounded(slot, args);
    }
    if (st == ST_LAZY) {
      return s.specLazy.invokeWithArguments(args);
    }
    Object payload;
    try {
      payload = s.specLazy.invokeWithArguments(args);
    } catch (StackOverflowError | RuntimeException e) {
      s.aborts.incrementAndGet();
      throw e;
    }
    ProbeBox box = new ProbeBox(slot, payload);
    int n = s.allocated.incrementAndGet();
    if (n >= WARMUP_PROBE_SAMPLES) {
      decideOnce(s);
    }
    return box;
  }

  /**
   * Wave 41 v2: observe downstream consumption of a warmup probe.
   * First-consumption latches exactly once, so {@code forced} never
   * double-counts under races.
   *
   * @return the wrapped lazy value.
   */
  public static Object consumeProbe(ProbeBox box) {
    // W293: latch first, look the site up only on the winning CAS.
    // Repeat consumes (the steady-state shape) pay no V2_BY_INDEX.get
    // at all; first-consume counting is exactly as before.
    if (box.consumed.compareAndSet(false, true)) {
      V2_BY_INDEX.get(box.slot).forced.incrementAndGet();
    }
    return box.payload;
  }

  /**
   * Wave 41 v2 bounded eager target: peek captures (C-11), run at most
   * {@link #EAGER_BUDGET} generated steps, and on ANY fault allocate the
   * unevaluated fallback without entering it (C-12). Only
   * {@link RuntimeException} and a bounded-depth {@link StackOverflowError}
   * revert; any other {@link Throwable} (notably {@link OutOfMemoryError})
   * propagates, never masked.
   */
  static Object eagerBounded(int slot, Object[] args) throws Throwable {
    V2Site s = V2_BY_INDEX.get(slot);
    if (s.state.get() == ST_LAZY) {
      return s.specLazy.invokeWithArguments(args);
    }
    s.evals.incrementAndGet();
    Object[] checked;
    try {
      checked = peekAll(args);
    } catch (SpeculationProfiler.SpeculativeAbort a) {
      return abortToLazy(s, args, true);
    }
    try {
      return s.specFast.invokeWithArguments(checked);
    } catch (StackOverflowError | RuntimeException e) {
      return abortToLazy(s, args, false);
    }
  }

  /**
   * Wave 41 v2 abort path (C-12): count the abort, flip permanently lazy
   * once the abort rate exceeds 2%, then allocate the unevaluated
   * fallback — allocate-only, NEVER entered here.
   */
  private static Object abortToLazy(V2Site s, Object[] args, boolean outerThunk)
      throws Throwable {
    s.aborts.incrementAndGet();
    if (outerThunk) {
      s.outerThunkAborts.incrementAndGet();
    }
    flipLazyOnAbortRate(s);
    return s.specLazy.invokeWithArguments(args);
  }

  /** Wave 41 v2 zero-waste lazy target: allocate, no speculation, no accounting. */
  static Object lazyAlloc(int slot, Object[] args) throws Throwable {
    return V2_BY_INDEX.get(slot).specLazy.invokeWithArguments(args);
  }

  /**
   * Wave 41 v2 single decider: at sample 16, commit to fast only when at
   * least {@link #WARMUP_FORCE_MIN} probes were consumed with zero
   * aborts; otherwise revert permanently to lazy. Exactly one winner via
   * CAS; losers keep their (still valid) warmup boxes.
   */
  private static void decideOnce(V2Site s) {
    int next =
        (s.forced.get() >= WARMUP_FORCE_MIN && s.aborts.get() == 0) ? ST_FAST : ST_LAZY;
    if (!s.state.compareAndSet(ST_WARMUP, next)) {
      return;
    }
    s.callSite.setTarget(next == ST_FAST ? s.fastTarget : s.lazyTarget);
    s.targetChanges.incrementAndGet();
    enqueueSync(s.callSite);
  }

  /**
   * Wave 41 v2 steady-state guard: a committed fast site flips permanently
   * lazy once cumulative {@code aborts / evals} exceeds 2%. CAS keeps the
   * flip exactly-once; lazy sites never leave.
   */
  private static void flipLazyOnAbortRate(V2Site s) {
    if (s.state.get() != ST_FAST) {
      return;
    }
    long aborts = s.aborts.get();
    long evals = Math.max(1, s.evals.get());
    if (aborts * ABORT_FLIP_DEN <= evals * ABORT_FLIP_NUM) {
      return;
    }
    if (!s.state.compareAndSet(ST_FAST, ST_LAZY)) {
      return;
    }
    s.callSite.setTarget(s.lazyTarget);
    s.targetChanges.incrementAndGet();
    enqueueSync(s.callSite);
  }

  /** Wave 41 v2: adapt a generic two-arg adapter to one site's type. */
  private static MethodHandle adaptToSite(MethodHandle generic, int slot, MethodType type) {
    try {
      return MethodHandles.insertArguments(generic, 0, slot)
          .asCollector(Object[].class, type.parameterCount())
          .asType(type);
    } catch (Throwable t) {
      throw adapterFail(type, t);
    }
  }

  /**
   * Wave 41 v2: create (or fetch) a site for one host class and site id,
   * parking its call site at {@code warmupProbe}.
   */
  private static synchronized CallSite callSiteForV2(Class<?> host, int siteId, MethodType type,
      MethodHandle specFast, MethodHandle specLazy) {
    String key = host.getName() + "#" + siteId;
    V2Site existing = V2_SITES.get(key);
    if (existing != null) {
      return existing.callSite;
    }
    int slot = V2_BY_INDEX.size();
    MutableCallSite callSite = new MutableCallSite(adaptToSite(WARMUP_PROBE, slot, type));
    V2Site site = new V2Site(key, specFast, specLazy, callSite,
        adaptToSite(EAGER_BOUNDED, slot, type), adaptToSite(LAZY_ALLOC, slot, type));
    V2_BY_INDEX.add(site);
    V2_SITES.put(key, site);
    return callSite;
  }

  /** Cold bootstrap-link refusals (See Note [B3 Vec Spec Inline Budget] in SpeculationProfiler). */
  private static BootstrapMethodError bootstrapReturnFail(MethodType type) {
    return new BootstrapMethodError(
        "SpeculativeEvalBootstrap call-site type must return Object, got " + type);
  }

  /** Cold bootstrap-arity refusal (See Note [B3 Vec Spec Inline Budget] in SpeculationProfiler). */
  private static BootstrapMethodError bootstrapArityFail(MethodType type) {
    return new BootstrapMethodError(
        "SpeculativeEvalBootstrap call-site type must be ()Object, got " + type);
  }

  /** Cold unknown-slot refusal (See Note [B3 Vec Spec Inline Budget] in SpeculationProfiler). */
  private static BootstrapMethodError unknownSlotFail(int slot, Throwable cause) {
    return new BootstrapMethodError("unknown speculation slot " + slot, cause);
  }

  /** Cold site-access refusal (See Note [B3 Vec Spec Inline Budget] in SpeculationProfiler). */
  private static BootstrapMethodError siteAccessFail(int slot, SecurityException cause) {
    return new BootstrapMethodError("speculation site access denied at slot " + slot, cause);
  }

  /** Cold adapter refusal (See Note [B3 Vec Spec Inline Budget] in SpeculationProfiler). */
  private static BootstrapMethodError adapterFail(MethodType type, Throwable cause) {
    return new BootstrapMethodError("speculation v2 adapter ill-typed for " + type, cause);
  }

  /** Cold unknown-v2-site refusal (See Note [B3 Vec Spec Inline Budget] in SpeculationProfiler). */
  private static IllegalStateException unknownV2SiteFail(int siteId) {
    return new IllegalStateException("unknown v2 speculation site " + siteId);
  }

  /** Wave 41 v2: the call site for one host class and site id. */
  static MutableCallSite v2CallSite(Class<?> host, int siteId) {
    V2Site s = V2_SITES.get(host.getName() + "#" + siteId);
    if (s == null) {
      throw unknownV2SiteFail(siteId);
    }
    return s.callSite;
  }

  /** Wave 41 v2: observable counters for one host class and site id. */
  public static V2Stats v2Stats(Class<?> host, int siteId) {
    V2Site s = V2_SITES.get(host.getName() + "#" + siteId);
    if (s == null) {
      throw unknownV2SiteFail(siteId);
    }
    return new V2Stats(s.state.get(), s.allocated.get(), s.forced.get(), s.aborts.get(),
        s.evals.get(), s.outerThunkAborts.get(), s.targetChanges.get());
  }

  /** Wave 41 v2: forget every site and drain sync state. Test-only affordance. */
  public static synchronized void v2Reset() {
    V2_SITES.clear();
    V2_BY_INDEX.clear();
    SYNC_QUEUE.clear();
    PENDING_SYNCS.set(0);
    SYNC_BATCHES.set(0);
  }
}
