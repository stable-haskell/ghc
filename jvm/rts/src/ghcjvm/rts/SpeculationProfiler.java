// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.lang.invoke.MutableCallSite;
import java.util.List;
import java.util.Map;
import java.util.TreeMap;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.CopyOnWriteArrayList;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.function.Supplier;

// Note [B3 Vec Spec Inline Budget]
//
// Every hot method in this slice (speculative fast/lazy targets, probe
// accounting, shadow resolve, S0 lease ops, unsafe-FFI leaves, Valhalla
// carrier constructors, re-enter resume) stays at most 325 bytes of
// bytecode (-XX:FreqInlineSize=325), verified from real compiled .class
// bytes by PerfRtsVecSpecB3Check. Cold exception, bounds-refusal, and
// diagnostic formatting lives in private *Fail builders (byte-identical
// messages, same exception classes); slow copy/classify tails move to
// outlined helpers, so hot bodies carry zero invokedynamic string
// concatenation and no per-call temporary arrays or carrier boxes.
// Vector lane kernels keep the same budget under PerfRtsVecSimdB3Check.
// No flags, no workload special-casing (INV-QUAL-006); JMM VarHandle
// ordering, INV-STACK-001..005, and exact IEEE-754/vector-bounds refusals
// are unchanged.

/**
 * W15-2 Tier-2 policy: lightweight per-site profiled speculation accounting.
 *
 * <p>A speculation site is a non-recursive {@code let} thunk whose right-hand
 * side the compiler could not prove totally eager (Tier 1) but could bound
 * symbolically (Tier 2): a call to a pure helper inlined under a fixed step
 * fuel. Each site is keyed by a compiler-assigned string (module plus binder
 * identity); this table records dynamic attempts, successes and clean aborts.
 *
 * <p>A site stays enabled while its abort ratio is at most 12.5%: it flips
 * permanently lazy once more than {@link #ABORT_FLIP_THRESHOLD} aborts have
 * been observed and aborts outnumber one eighth of attempts (for example,
 * more than 8 aborts in 64 attempts). The threshold needs a minimum evidence
 * mass so a cold site never flips on its first aborts.
 *
 * <p>Thread-safety is best-effort by design: counters are atomic and the
 * flip decision reads a consistent-enough snapshot. A missed flip under a
 * race only delays laziness by one attempt; it can never force speculation
 * of a partial operation, because the actual guard always precedes any
 * speculative step.
 *
 * <p>Wave 32E: each speculative site additionally owns a dense integer slot
 * and a {@link MutableCallSite} whose initial target runs the bounded-fuel
 * fault-reverting fast path ({@link #fastPath(int)} catching arithmetic /
 * div-zero / bounce aborts with no observable side effects and falling back
 * to the exact lazy {@code Thunk} factory). The site tracks force-rate and
 * abort-rate with zero steady-state atomic contention once settled: after
 * {@link #WARMUP_SAMPLES} samples with force-rate {@code >= 99%} and
 * abort-rate {@code <= 12.5%} the fast target is frozen in place (no map
 * lookups, no counter increments on the hot path) so C2/Graal inlines the
 * speculative fast path. When abort-rate exceeds {@code 12.5%} (more than
 * {@link #ABORT_FLIP_THRESHOLD} aborts) or the force-rate drops below
 * {@code 87.5%}, the site flips permanently to the zero-waste lazy fallback
 * via a single {@code MutableCallSite#setTarget} plus {@code syncAll} (zero
 * steady-state {@code setTarget} thrash).
 *
 * <p>Non-strict semantics stay 100% exact: any fault during speculation
 * materializes the unevaluated {@code Thunk}, so {@code const 42 (1 `div`
 * 0) == 42} holds bit-for-bit.
 *
 * <p>Generated code never names this class directly (guest {@code
 * invokedynamic} sites resolve through {@link SpeculativeEvalBootstrap},
 * which is the allowlisted entry); the profiler itself stays out of {@link
 * Loader#RTS_ALLOWLIST} per INV-HEAP-005.
 */
public final class SpeculationProfiler {
  private SpeculationProfiler() {}

  /** Bounded speculative worker fuel: at most this many pure steps per attempt. */
  public static final int SPECULATION_BUDGET = 16;

  /**
   * Wave 32E: upper fuel bound for a speculative attempt. Sites whose static
   * Tier-3 estimate exceeds {@link #SPECULATION_BUDGET} but fits this bound
   * may still speculate under fault reversion; anything larger stays lazy.
   */
  public static final int SPECULATION_MAX_FUEL = 32;

  /** A site flips permanently lazy once aborts exceed this count (with ratio &gt; 1/8). */
  public static final int ABORT_FLIP_THRESHOLD = 8;

  /**
   * Wave 32E: warmup samples before a site may settle fast (freeze the
   * zero-overhead target) or flip lazy on force-rate. Matches the Tier-2
   * evidence mass convention (64 attempts) so a cold site never settles or
   * flips on its first aborts.
   */
  public static final int WARMUP_SAMPLES = 64;

  /**
   * Wave 32E: a settled site keeps the fast target only while force-rate is
   * at least 99% (at most ~1 unused or aborted attempt per 100). Stored as a
   * numerator/denominator pair to keep the check exact in integer arithmetic.
   */
  public static final int SETTLE_FORCE_NUM = 99;

  /** Wave 32E: denominator of the settle force-rate bound (percent scale). */
  public static final int SETTLE_FORCE_DEN = 100;

  /**
   * Wave 32E: a site flips permanently lazy once it has at least 8 attempts
   * and its force-rate drops below 87.5% (7/8) — the symmetric complement of
   * the 12.5% abort bound, so the 56-success/8-abort warmup point (exactly
   * 87.5%) still speculates while any worse mix flips.
   */
  public static final int DISCARD_FLIP_NUM = 7;

  /** Wave 32E: denominator of the discard-flip force-rate bound (eighths). */
  public static final int DISCARD_FLIP_DEN = 8;

  /** Wave 32E: minimum attempts before the discard force-rate flip applies. */
  public static final int DISCARD_FLIP_MIN_ATTEMPTS = 8;

  /**
   * Wave 32E: fault-reversion signal. A speculative fast path throws this
   * (or lets arithmetic/bounce faults surface as {@link RuntimeException} /
   * {@link StackOverflowError}) to abort cleanly with no observable side
   * effects; the site then materializes the exact unevaluated {@code Thunk}.
   */
  public static final class SpeculativeAbort extends RuntimeException {
    @java.io.Serial private static final long serialVersionUID = 1L;

    /** @param site the speculation site key that bounced. */
    public SpeculativeAbort(String site) {
      super("speculative bounce at " + site);
    }
  }

  private static final class Site {
    final String key;
    final AtomicInteger attempts = new AtomicInteger();
    final AtomicInteger aborts = new AtomicInteger();
    final AtomicInteger successes = new AtomicInteger();
    /** Wave 32E: attempts that found an unused (unforced) speculative value. */
    final AtomicInteger discards = new AtomicInteger();
    /** Latched once the flip condition trips; a flip is permanent. */
    volatile boolean lazy;
    /**
     * Wave 32E: latched once warmup passes with force-rate {@code >= 99%}
     * and abort-rate {@code <= 12.5%}. The fast target is frozen: accounting
     * stops (zero steady-state atomic contention) until a later abort or
     * discard un-settles the site.
     */
    volatile boolean settledFast;
    /** Wave 32E: the fault-reverting {@code MutableCallSite}; null until registered. */
    volatile MutableCallSite callSite;
    /** Wave 32E: explicit {@code setTarget} calls (flip = exactly 1; settle = 0). */
    final AtomicInteger setTargetCalls = new AtomicInteger();
    /** Wave 32E: latched once the call-site target has flipped to lazy. */
    volatile boolean flippedTarget;
    volatile Supplier<Object> fast = () -> {
      throw new SpeculativeAbort("<unregistered>");
    };
    volatile Supplier<Object> lazyFactory = () -> {
      throw new IllegalStateException("unregistered speculative site");
    };

    Site(String key) {
      this.key = key;
    }
  }

  private static final ConcurrentHashMap<String, Site> SITES = new ConcurrentHashMap<>();

  /**
   * Wave 32E: dense slots backing {@code invokedynamic} integer site ids.
   * Copy-on-write: registration (rare, under lock) copies, while {@link
   * #fastPath(int)} reads lock-free with zero steady-state contention.
   */
  private static final List<Site> BY_SLOT = new CopyOnWriteArrayList<>();

  private static final MethodHandle FAST_PATH;
  private static final MethodHandle LAZY_PATH;

  static {
    try {
      MethodHandles.Lookup lookup = MethodHandles.lookup();
      FAST_PATH = lookup.findStatic(SpeculationProfiler.class, "fastPath",
          MethodType.methodType(Object.class, int.class));
      LAZY_PATH = lookup.findStatic(SpeculationProfiler.class, "lazyPath",
          MethodType.methodType(Object.class, int.class));
    } catch (ReflectiveOperationException e) {
      throw new ExceptionInInitializerError(e);
    }
  }

  private static Site site(String key) {
    Site s = SITES.get(key);
    if (s != null) {
      return s;
    }
    Site fresh = new Site(key);
    return fresh;
  }

  /**
   * B3 zero-alloc site factory (See Note [B3 Vec Spec Inline Budget]): the
   * non-capturing constructor reference is bound once at class init, so
   * accounting entries carry no per-call {@code invokedynamic} linkage.
   */
  private static final java.util.function.Function<String, Site> SITE_FACTORY = Site::new;

  private static Site liveSite(String key) {
    return SITES.computeIfAbsent(key, SITE_FACTORY);
  }

  private static Site slotSite(int slot) {
    if (slot < 0 || slot >= BY_SLOT.size()) {
      throw unknownSlotFail(slot);
    }
    return BY_SLOT.get(slot);
  }

  /** Cold unknown-slot refusal (See Note [B3 Vec Spec Inline Budget]). */
  private static IllegalArgumentException unknownSlotFail(int slot) {
    return new IllegalArgumentException("unknown speculation slot " + slot);
  }

  /**
   * True while the site may still speculate: fresh sites are optimistic,
   * and a site flips permanently lazy once aborts exceed {@link
   * #ABORT_FLIP_THRESHOLD} with an abort ratio above 12.5%.
   */
  public static boolean shouldSpeculate(String key) {
    Site s = SITES.get(key);
    return s == null || !s.lazy;
  }

  /**
   * W313: saturating increment — a counter at {@link Integer#MAX_VALUE}
   * stays there instead of wrapping negative and corrupting every ratio
   * derived from attempts/successes/aborts/discards.
   */
  private static int incSaturated(AtomicInteger counter) {
    for (;;) {
      int cur = counter.get();
      if (cur >= Integer.MAX_VALUE) {
        return cur;
      }
      if (counter.compareAndSet(cur, cur + 1)) {
        return cur + 1;
      }
    }
  }

  /** Record one speculative attempt that ran to a value within budget. */
  public static void recordSuccess(String key) {
    Site s = liveSite(key);
    if (s.settledFast) {
      return;
    }
    incSaturated(s.attempts);
    incSaturated(s.successes);
    maybeSettle(s);
  }

  /**
   * Record one attempt aborted cleanly before any partial operation (fuel
   * exhausted, div-by-zero guard tripped, raise reached, or an unevaluated
   * inner thunk met): the attempt fell back to the lazy {@code Thunk}.
   */
  public static void recordAbort(String key) {
    Site s = liveSite(key);
    s.settledFast = false;
    incSaturated(s.attempts);
    int aborts = incSaturated(s.aborts);
    if (!s.lazy
        && aborts > ABORT_FLIP_THRESHOLD
        && (long) aborts * 8L > (long) s.attempts.get()) {
      flipLazy(s);
    }
  }

  /**
   * Wave 32E: record one speculative evaluation whose value was never
   * forced (an unused {@code const} argument, a discarded branch). Counts
   * toward the force-rate; once the site holds at least {@link
   * #DISCARD_FLIP_MIN_ATTEMPTS} attempts with force-rate below 87.5% it
   * flips permanently lazy.
   */
  public static void recordDiscard(String key) {
    Site s = liveSite(key);
    s.settledFast = false;
    int attempts = incSaturated(s.attempts);
    incSaturated(s.discards);
    if (!s.lazy
        && attempts >= DISCARD_FLIP_MIN_ATTEMPTS
        && (long) s.successes.get() * DISCARD_FLIP_DEN
            < (long) attempts * DISCARD_FLIP_NUM) {
      flipLazy(s);
    }
  }

  /** Wave 32E: settle a warm high-force-rate site onto the frozen fast target. */
  private static void maybeSettle(Site s) {
    if (s.lazy || s.settledFast) {
      return;
    }
    int attempts = s.attempts.get();
    if (attempts < WARMUP_SAMPLES) {
      return;
    }
    int aborts = s.aborts.get();
    int successes = s.successes.get();
    if ((long) aborts * 8L <= (long) attempts
        && (long) successes * SETTLE_FORCE_DEN >= (long) attempts * SETTLE_FORCE_NUM) {
      s.settledFast = true;
    }
  }

  /** Wave 32E: latch a site permanently lazy and flip its call site once. */
  private static void flipLazy(Site s) {
    s.lazy = true;
    s.settledFast = false;
    flipTarget(s);
  }

  /** Wave 32E: point the call site at the lazy fallback exactly once. */
  private static void flipTarget(Site s) {
    MutableCallSite callSite = s.callSite;
    if (callSite == null || s.flippedTarget) {
      return;
    }
    synchronized (s) {
      if (s.flippedTarget || s.callSite == null) {
        return;
      }
      try {
        MethodHandle lazy = MethodHandles.insertArguments(LAZY_PATH, 0, slotOf(s));
        s.callSite.setTarget(lazy);
        MutableCallSite.syncAll(new MutableCallSite[] {s.callSite});
        incSaturated(s.setTargetCalls);
        s.flippedTarget = true;
      } catch (Throwable t) {
        throw flipFail(s.key, t);
      }
    }
  }

  private static synchronized int slotOf(Site s) {
    int slot = BY_SLOT.indexOf(s);
    if (slot < 0) {
      BY_SLOT.add(s);
      return BY_SLOT.size() - 1;
    }
    return slot;
  }

  /**
   * Wave 32E: register (or re-register) a speculation site's evaluators and
   * return its dense integer slot. The fast supplier runs the bounded-fuel
   * speculative body; the lazy factory materializes the exact unevaluated
   * {@code Thunk}. Re-registration replaces the evaluators without clearing
   * counters or the lazy latch (test affordance; production sites register
   * once).
   *
   * @return the dense slot id carried as the {@code invokedynamic} static arg.
   */
  public static synchronized int registerSpeculativeSite(
      String key, Supplier<Object> fast, Supplier<Object> lazyFactory) {
    Site s = liveSite(key);
    if (fast != null) {
      s.fast = fast;
    }
    if (lazyFactory != null) {
      s.lazyFactory = lazyFactory;
    }
    if (s.callSite == null) {
      int slot = slotOf(s);
      try {
        s.callSite = new MutableCallSite(
            MethodHandles.insertArguments(FAST_PATH, 0, slot));
      } catch (Throwable t) {
        throw setupFail(key, t);
      }
    }
    return slotOf(s);
  }

  /**
   * Wave 32E: the fault-reverting fast target of a site. Catches arithmetic
   * faults, div-zero, bounce aborts and Haskell-error carriers (all {@link
   * RuntimeException} plus a bounded-depth defensive {@link
   * StackOverflowError}, mirroring {@code JvmDirectSupport}) with no
   * observable side effects, records the abort, and materializes the exact
   * lazy {@code Thunk}. Any other {@link Throwable} (notably {@link
   * OutOfMemoryError} and thread-kill signals) propagates, never masked.
   */
  public static Object fastPath(int slot) {
    Site s = slotSite(slot);
    try {
      Object value = s.fast.get();
      if (s.settledFast) {
        return value;
      }
      incSaturated(s.attempts);
      incSaturated(s.successes);
      maybeSettle(s);
      return value;
    } catch (StackOverflowError | RuntimeException e) {
      recordAbort(s.key);
      return s.lazyFactory.get();
    }
  }

  /**
   * Wave 32E: the zero-waste lazy fallback target. Allocates the exact
   * unevaluated {@code Thunk} with no speculation and no accounting (the
   * site already decided; steady-state contention stays zero).
   */
  public static Object lazyPath(int slot) {
    return slotSite(slot).lazyFactory.get();
  }

  /**
   * Wave 32E: evaluate one speculation site through its current {@link
   * MutableCallSite} target (fast while speculating, lazy after a flip).
   * Faults inside speculation never escape: the fast target reverts to the
   * lazy {@code Thunk} (see {@link #fastPath(int)}).
   */
  public static Object evaluate(String key) {
    MutableCallSite callSite = liveSite(key).callSite;
    if (callSite == null) {
      throw unregisteredSiteFail(key);
    }
    try {
      return callSite.getTarget().invoke();
    } catch (Throwable t) {
      throw leakFail(key, t);
    }
  }

  /** Wave 32E: dense slot for a site key, registering the site on demand. */
  public static synchronized int slotFor(String key) {
    return slotOf(liveSite(key));
  }

  /** Wave 32E: the {@link MutableCallSite} for a slot id (bootstrap path). */
  public static MutableCallSite callSiteForSlot(int slot) {
    Site s = slotSite(slot);
    MutableCallSite callSite = s.callSite;
    if (callSite == null) {
      throw unregisteredSlotFail(slot);
    }
    return callSite;
  }

  /** Wave 32E: the {@link MutableCallSite} for a site key. */
  public static MutableCallSite callSiteFor(String key) {
    Site s = liveSite(key);
    if (s.callSite == null) {
      registerSpeculativeSite(key, s.fast, s.lazyFactory);
      s = liveSite(key);
    }
    return s.callSite;
  }

  /** Wave 32E: explicit {@code setTarget} calls on a site (flip = 1, settle = 0). */
  public static int setTargetCount(String key) {
    return site(key).setTargetCalls.get();
  }

  /** Wave 32E: discards observed for a site (0 when the site never discarded). */
  public static int discards(String key) {
    return site(key).discards.get();
  }

  /** Wave 32E: observed force-rate successes/attempts in {@code [0, 1]}. */
  public static double forceRate(String key) {
    Site s = site(key);
    int attempts = s.attempts.get();
    if (attempts == 0) {
      return 1.0d;
    }
    double rate = (double) s.successes.get() / (double) attempts;
    return rate < 0.0d ? 0.0d : (rate > 1.0d ? 1.0d : rate);
  }

  /** Wave 32E: observed abort-rate aborts/attempts in {@code [0, 1]}. */
  public static double abortRate(String key) {
    Site s = site(key);
    int attempts = s.attempts.get();
    if (attempts == 0) {
      return 0.0d;
    }
    double rate = (double) s.aborts.get() / (double) attempts;
    return rate < 0.0d ? 0.0d : (rate > 1.0d ? 1.0d : rate);
  }

  /** Wave 32E: true once the site froze onto the zero-overhead fast target. */
  public static boolean isSettledFast(String key) {
    return site(key).settledFast;
  }

  /** True once {@code steps} reaches {@link #SPECULATION_BUDGET}. */
  public static boolean budgetExhausted(int steps) {
    return steps >= SPECULATION_BUDGET;
  }

  /** Attempts observed for a site (0 when the site never ran). */
  public static int attempts(String key) {
    return site(key).attempts.get();
  }

  /** Clean aborts observed for a site (0 when the site never aborted). */
  public static int aborts(String key) {
    return site(key).aborts.get();
  }

  /** Within-budget successes observed for a site. */
  public static int successes(String key) {
    return site(key).successes.get();
  }

  /** Cold diagnostic row for {@link #snapshot} (See Note [B3 Vec Spec Inline Budget]). */
  private static String snapshotRow(String key, Site s) {
    return "attempts=" + s.attempts.get()
        + " successes=" + s.successes.get()
        + " aborts=" + s.aborts.get()
        + " speculate=" + shouldSpeculate(key);
  }

  /** Cold flip refusal (See Note [B3 Vec Spec Inline Budget]). */
  private static IllegalStateException flipFail(String key, Throwable t) {
    return new IllegalStateException("speculation flip failed at " + key, t);
  }

  /** Cold setup refusal (See Note [B3 Vec Spec Inline Budget]). */
  private static IllegalStateException setupFail(String key, Throwable t) {
    return new IllegalStateException("speculation site setup failed at " + key, t);
  }

  /** Cold unregistered-site refusal (See Note [B3 Vec Spec Inline Budget]). */
  private static IllegalStateException unregisteredSiteFail(String key) {
    return new IllegalStateException("unregistered speculation site " + key);
  }

  /** Cold leak refusal (See Note [B3 Vec Spec Inline Budget]). */
  private static AssertionError leakFail(String key, Throwable t) {
    return new AssertionError("speculation leaked at " + key, t);
  }

  /** Cold unregistered-slot refusal (See Note [B3 Vec Spec Inline Budget]). */
  private static IllegalStateException unregisteredSlotFail(int slot) {
    return new IllegalStateException("unregistered speculation slot " + slot);
  }

  /** Deterministic snapshot of every observed site, for tests and reports. */
  public static Map<String, String> snapshot() {
    Map<String, String> out = new TreeMap<>();
    for (Map.Entry<String, Site> e : SITES.entrySet()) {
      out.put(e.getKey(), snapshotRow(e.getKey(), e.getValue()));
    }
    return out;
  }

  /** Forget every site. Test-only affordance; production sites are monotonic. */
  public static synchronized void reset() {
    SITES.clear();
    BY_SLOT.clear();
  }
}
