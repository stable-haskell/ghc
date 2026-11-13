// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.Map;
import java.util.TreeMap;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.atomic.AtomicInteger;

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
 * <p>Generated code does not reference this class (Tier-2 speculation is
 * discharged statically: provably total sites evaluate inline, every other
 * site keeps the lazy {@code Thunk} shape), so it is deliberately absent
 * from {@link Loader#RTS_ALLOWLIST}.
 */
public final class SpeculationProfiler {
  private SpeculationProfiler() {}

  /** Bounded speculative worker fuel: at most this many pure steps per attempt. */
  public static final int SPECULATION_BUDGET = 16;

  /** A site flips permanently lazy once aborts exceed this count (with ratio &gt; 1/8). */
  public static final int ABORT_FLIP_THRESHOLD = 8;

  private static final class Site {
    final AtomicInteger attempts = new AtomicInteger();
    final AtomicInteger aborts = new AtomicInteger();
    final AtomicInteger successes = new AtomicInteger();
    /** Latched once the flip condition trips; a flip is permanent. */
    volatile boolean lazy;
  }

  private static final ConcurrentHashMap<String, Site> SITES = new ConcurrentHashMap<>();

  private static Site site(String key) {
    Site s = SITES.get(key);
    return s == null ? new Site() : s;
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

  /** Record one speculative attempt that ran to a value within budget. */
  public static void recordSuccess(String key) {
    Site s = SITES.computeIfAbsent(key, k -> new Site());
    s.attempts.incrementAndGet();
    s.successes.incrementAndGet();
  }

  /**
   * Record one attempt aborted cleanly before any partial operation (fuel
   * exhausted, div-by-zero guard tripped, raise reached, or an unevaluated
   * inner thunk met): the attempt fell back to the lazy {@code Thunk}.
   */
  public static void recordAbort(String key) {
    Site s = SITES.computeIfAbsent(key, k -> new Site());
    s.attempts.incrementAndGet();
    int aborts = s.aborts.incrementAndGet();
    if (!s.lazy
        && aborts > ABORT_FLIP_THRESHOLD
        && (long) aborts * 8L > (long) s.attempts.get()) {
      s.lazy = true;
    }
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

  /** Deterministic snapshot of every observed site, for tests and reports. */
  public static Map<String, String> snapshot() {
    Map<String, String> out = new TreeMap<>();
    for (Map.Entry<String, Site> e : SITES.entrySet()) {
      Site s = e.getValue();
      out.put(e.getKey(),
          "attempts=" + s.attempts.get()
              + " successes=" + s.successes.get()
              + " aborts=" + s.aborts.get()
              + " speculate=" + shouldSpeculate(e.getKey()));
    }
    return out;
  }

  /** Forget every site. Test-only affordance; production sites are monotonic. */
  public static void reset() {
    SITES.clear();
  }
}
