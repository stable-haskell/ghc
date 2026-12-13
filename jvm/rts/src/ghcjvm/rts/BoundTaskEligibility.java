// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayDeque;

/**
 * Two-way bound-task eligibility (Goal 0028 bound-task slice; adopted seam in
 * Goal 0024).
 *
 * <p>The bound fiber runs ONLY on its attached task, and the attached task
 * runs ONLY the bound fiber. Unbound children NEVER run on the bound task's
 * attached carrier — including across YIELD (re-queued READY) and BLOCK
 * (re-queued at wake) — and the helper (any non-attached carrier running the
 * capability while the bound task is in native code) NEVER runs the bound
 * fiber. Symmetrically, helper work is NEVER released onto the attached
 * carrier: a HELPER search issued from the bound carrier reports
 * ALL_INELIGIBLE (work exists, but not for this carrier), never a FOUND
 * release. These are dispatch verdicts over run-queue membership, not flag
 * proofs: pthread/TLS identity proof runs after coordinator wiring.
 *
 * <p>{@link #search} finds the first eligible fiber in dispatch order. It is
 * read-only over the queue: it cannot drop or reorder entries (pinned by
 * test: size and order identical before and after). Empty and all-ineligible
 * are distinct outcomes: an all-ineligible queue holds work for the other
 * site and must NOT report idle.
 *
 * <p>Locking: none. Callers evaluate verdicts while holding {@link
 * RtsLock#LOCK} across the re-check → dequeue step (the MVar precedent);
 * this class takes no lock itself.
 */
public final class BoundTaskEligibility {
  private BoundTaskEligibility() {}

  /** Which site is asking for work. */
  public enum Site {
    /** The bound task's own carrier, running the bound fiber only. */
    BOUND_TASK,
    /** A helper carrier, running unbound work only. */
    HELPER
  }

  /** Per-fiber dispatch verdict. */
  public enum Verdict {
    /** May dispatch on this site. */
    ELIGIBLE,
    /** The bound fiber, asked off its task (helper site, or foreign carrier). */
    BOUND_FIBER_OFF_TASK,
    /** An unbound fiber, asked on the bound task's attached carrier. */
    UNBOUND_FIBER_ON_BOUND_TASK,
    /** Not dispatchable in its current state (not READY). */
    NOT_READY
  }

  /** Queue search outcome. */
  public enum Outcome {
    /** An eligible fiber was found; see {@link SearchResult#fiber}. */
    FOUND,
    /** The queue is empty: genuinely idle. */
    EMPTY,
    /**
     * The queue holds fibers but none is eligible on this site. Work for the
     * other site: the caller must NOT report idle and must NOT dequeue.
     */
    ALL_INELIGIBLE
  }

  /** Immutable search result. */
  public static final class SearchResult {
    private final Outcome outcome;
    private final Fiber fiber;
    private final int index;
    private final int scanned;

    SearchResult(Outcome outcome, Fiber fiber, int index, int scanned) {
      this.outcome = outcome;
      this.fiber = fiber;
      this.index = index;
      this.scanned = scanned;
    }

    /** The search outcome. */
    public Outcome outcome() {
      return outcome;
    }

    /** The first eligible fiber in dispatch order, or null unless FOUND. */
    public Fiber fiber() {
      return fiber;
    }

    /** Dispatch-order index of {@link #fiber}, or -1 unless FOUND. */
    public int index() {
      return index;
    }

    /** Fibers examined (queue size on EMPTY/ALL_INELIGIBLE, index+1 on FOUND). */
    public int scanned() {
      return scanned;
    }
  }

  /**
   * Verdict for dispatching {@code f} on the bound task's attached carrier.
   * ELIGIBLE exactly when {@code f} is the attached bound fiber, {@code self}
   * is the attached task carrier, and {@code f} is READY. Every unbound fiber
   * — including re-queued YIELD/BLOCK children — is refused.
   */
  /*
   * Note [B3 Eligibility Cold Outlining]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * All verdict entries are pure dispatch hot paths: the null-guard throws
   * below are the only exception legs and they construct out of line via
   * `failNull`, so `boundTaskVerdict` / `helperVerdict` / `search` carry no
   * allocation and stay under the C2 325B inline budget. Verdicts and
   * messages are byte-identical; locking (none; caller holds RtsLock) is
   * untouched.
   */
  public static Verdict boundTaskVerdict(Fiber f, BoundTask task, Thread self) {
    if (f == null) {
      throw failNull("BoundTaskEligibility fiber");
    }
    if (task == null) {
      throw failNull("BoundTaskEligibility task");
    }
    if (self == null) {
      throw failNull("BoundTaskEligibility carrier");
    }
    if (f != task.boundFiber()) {
      return Verdict.UNBOUND_FIBER_ON_BOUND_TASK;
    }
    if (self != task.boundCarrier()) {
      return Verdict.BOUND_FIBER_OFF_TASK;
    }
    if (f.state != FiberState.READY) {
      return Verdict.NOT_READY;
    }
    return Verdict.ELIGIBLE;
  }

  /**
   * Per-fiber verdict for dispatching {@code f} on a helper carrier. ELIGIBLE
   * exactly when {@code f} is not OS-bound and is READY. The attached bound
   * fiber — in any state, including re-queued READY after YIELD — is refused,
   * as is any other OS-bound fiber. Carrier-blind: the asking carrier is not
   * consulted, so this cannot refuse release onto the attached carrier; use
   * the three-argument overload (and {@link #search}, which uses it) when the
   * asking carrier is known.
   */
  public static Verdict helperVerdict(Fiber f, BoundTask task) {
    if (f == null) {
      throw failNull("BoundTaskEligibility fiber");
    }
    if (task == null) {
      throw failNull("BoundTaskEligibility task");
    }
    if (f == task.boundFiber() || f.osBound) {
      return Verdict.BOUND_FIBER_OFF_TASK;
    }
    if (f.state != FiberState.READY) {
      return Verdict.NOT_READY;
    }
    return Verdict.ELIGIBLE;
  }

  /**
   * Carrier-aware verdict for dispatching {@code f} on the helper site from
   * {@code self}. Extends the per-fiber rule with the release gate: a HELPER
   * search issued from the task's own attached carrier releases nothing —
   * every unbound fiber reports {@link Verdict#UNBOUND_FIBER_ON_BOUND_TASK},
   * because the bound carrier runs only its bound fiber, never helper work.
   * The bound-fiber/OS-bound refusal keeps precedence (it also fires for the
   * bound carrier asking about its own fiber).
   */
  public static Verdict helperVerdict(Fiber f, BoundTask task, Thread self) {
    if (f == null) {
      throw failNull("BoundTaskEligibility fiber");
    }
    if (task == null) {
      throw failNull("BoundTaskEligibility task");
    }
    if (self == null) {
      throw failNull("BoundTaskEligibility carrier");
    }
    if (f == task.boundFiber() || f.osBound) {
      return Verdict.BOUND_FIBER_OFF_TASK;
    }
    if (self == task.boundCarrier()) {
      return Verdict.UNBOUND_FIBER_ON_BOUND_TASK;
    }
    if (f.state != FiberState.READY) {
      return Verdict.NOT_READY;
    }
    return Verdict.ELIGIBLE;
  }

  /**
   * First eligible fiber in {@code runq} dispatch order for {@code site}.
   * Read-only: never removes, reorders, or otherwise mutates the queue.
   * {@code self} is the calling carrier on both sites: consulted on
   * BOUND_TASK for ownership, and on HELPER to refuse release onto the
   * attached carrier (an illegal unbound release reports ALL_INELIGIBLE,
   * never FOUND).
   */
  public static SearchResult search(ArrayDeque<Fiber> runq, Site site, BoundTask task, Thread self) {
    if (runq == null) {
      throw failNull("BoundTaskEligibility runq");
    }
    if (site == null) {
      throw failNull("BoundTaskEligibility site");
    }
    if (task == null) {
      throw failNull("BoundTaskEligibility task");
    }
    if (self == null) {
      throw failNull("BoundTaskEligibility carrier");
    }
    int index = 0;
    for (Fiber f : runq) {
      Verdict v =
          site == Site.BOUND_TASK ? boundTaskVerdict(f, task, self) : helperVerdict(f, task, self);
      if (v == Verdict.ELIGIBLE) {
        return new SearchResult(Outcome.FOUND, f, index, index + 1);
      }
      index++;
    }
    if (index == 0) {
      return new SearchResult(Outcome.EMPTY, null, -1, 0);
    }
    return new SearchResult(Outcome.ALL_INELIGIBLE, null, -1, index);
  }

  /**
   * Queue-membership eligibility on the bound carrier: true exactly when
   * {@code f} is OS-bound, is {@code task}'s attached bound fiber, and
   * {@code self} is the attached carrier. Unlike {@link #boundTaskVerdict}
   * this does not require READY: run-queue membership already encodes
   * readiness (a freshly forked child is RUNNING-but-queued, per
   * {@code Scheduler.forkConfigured}), so the Scheduler dequeue paths
   * gate on identity here and keep their existing state handling.
   */
  public static boolean queueBoundEligible(Fiber f, BoundTask task, Thread self) {
    if (f == null) {
      throw failNull("BoundTaskEligibility fiber");
    }
    if (task == null) {
      throw failNull("BoundTaskEligibility task");
    }
    if (self == null) {
      throw failNull("BoundTaskEligibility carrier");
    }
    return f.osBound && f == task.boundFiber() && self == task.boundCarrier();
  }

  /** Cold null-refusal builder (See Note [B3 Eligibility Cold Outlining]). */
  private static NullPointerException failNull(String message) {
    return new NullPointerException(message);
  }
}
