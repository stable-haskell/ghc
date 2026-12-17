// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.IdentityHashMap;
import java.util.Objects;

/**
 * M1 scheduler census: the stopped-world collection driver plus the
 * single-use scheduler epoch token that publishes staged census evidence.
 *
 * <p>The census is scheduler-owned and NON-SEMANTIC (INV-HEAP-002): every
 * registered fiber starts eligible, all non-DONE fibers stay eligible, and
 * after a successful semantic collection a captured DONE fiber is eligible
 * exactly when the collector's {@code fiberRetained} flag for its snapshot
 * index is true. Uncaptured fibers keep their prior eligibility and the
 * scheduler registry is never pruned here. Census membership never confers
 * liveness: the eligibility map is administration, never a pass root, and
 * {@link ThreadId#forFiber} memoization is untouched (never cleared or
 * replaced).
 *
 * <p>Protocol (single owner, stopped world): {@link #begin} opens an epoch
 * for a scheduler; the caller takes a {@link RootSnapshot} via {@link
 * WeakSnapshotTaker#take}, binds it with {@link Epoch#bind}, runs {@link
 * WeakTrace#runPass}, then publishes with {@link Epoch#publish} under {@link
 * RtsLock#LOCK} immediately after the successful pass returns and before
 * Haskell finalizer fibers or mutators resume. The token closes in a {@code
 * finally} before leaving the stopped-world scope. A snapshot failure, an
 * aborted pass, a cancelled (closed) token, a wrong scheduler, a wrong
 * snapshot, or a superseded-or-consumed epoch publishes nothing and preserves
 * the old eligibility.
 *
 * <p>{@link #collect} is the first production-shaped caller of {@link
 * WeakSnapshotTaker#take} / {@link WeakTrace#runPass}: it runs the real
 * semantic pass over the live scheduler (never a registry-only listing, never
 * a host {@code System.gc} substitution) and publishes the staged census on
 * success. It does not schedule Haskell finalizer actions ({@link
 * WeakTrace.Death#action}): that service follow-up stays coordinator-owned,
 * as does the production trigger site (weak-registry pass service / Goal 0027
 * {@code performGC} routing), which must call {@link #collect} (or the
 * epoch protocol) with its BLOCK-boundary fiber.
 *
 * <p>Not thread-safe: one epoch has one owning stopped-world caller. The
 * generation check and the eligibility update are atomic under {@link
 * RtsLock#LOCK} inside {@link Scheduler#censusPublish}; everything else is
 * the owner's private state.
 *
 * <p>B3 inline budget: See Note [B3 ThrowTo-Stm Inline Budget] in {@link
 * Stm}. The two collect entries share the {@link #publishedResult}, {@link
 * #staleResult}, and {@link #snapshotFailedResult} builders below (one
 * outcome-assembly site instead of two inline copies); verdicts unchanged.
 *
 * <p>Bounded {@code listThreads#} snapshots (pixel w188-05): {@link
 * #boundedThreadIds} serves the census-eligible prefix through the same
 * epoch-cached holder array as {@code listThreads#}, truncated to the
 * caller's limit and to {@link #MAX_CENSUS_SNAPSHOT}. The cap bounds one
 * call's allocation even for an unbounded limit, so a hostile or careless
 * caller cannot force a proportional-to-history array; DONE fibers read
 * eligible while the census keeps them, exactly as in {@code listThreads#}.
 */
public final class ThreadCensus {
  private ThreadCensus() {}

  /** {@link #collect} outcome. Only {@link #PUBLISHED} changes the census. */
  public enum Outcome {
    /** The pass succeeded and the staged census published. */
    PUBLISHED,
    /** The pass aborted; nothing published, old eligibility preserved. */
    ABORTED,
    /** The snapshot failed; no pass ran, nothing published. */
    SNAPSHOT_FAILED,
    /**
     * The pass succeeded but the epoch could not publish (superseded,
     * consumed, or evidence mismatch); nothing published.
     */
    STALE
  }

  /** Immutable {@link #collect} result. */
  public static final class CollectResult {
    /** What happened. Never null. */
    public final Outcome outcome;
    /** The pass result, or {@code null} when no pass ran. */
    public final WeakTrace.PassResult pass;
    /** Detail for non-published outcomes, or {@code null} when published. */
    public final String reason;

    CollectResult(Outcome outcome, WeakTrace.PassResult pass, String reason) {
      this.outcome = Objects.requireNonNull(outcome, "ThreadCensus outcome");
      this.pass = pass;
      this.reason = reason;
    }

    /** True exactly when the census changed. */
    public boolean published() {
      return outcome == Outcome.PUBLISHED;
    }
  }

  /**
   * B3 shared outcome builders (See Note [B3 ThrowTo-Stm Inline Budget] in
   * {@link Stm}): {@link #collect} and {@link #collectRuntime} assemble the
   * same three terminal outcomes, so they share one site each. Verdicts and
   * reasons verbatim; no new allocation shape (one {@link CollectResult}
   * per exit either way).
   */
  private static final String STALE_REASON =
      "epoch superseded, consumed, or evidence mismatch";

  private static CollectResult publishedResult(WeakTrace.PassResult pass) {
    return new CollectResult(Outcome.PUBLISHED, pass, null);
  }

  private static CollectResult staleResult(WeakTrace.PassResult pass) {
    return new CollectResult(Outcome.STALE, pass, STALE_REASON);
  }

  private static CollectResult snapshotFailedResult(
      RootSnapshot.SnapshotFailedException e) {
    return new CollectResult(Outcome.SNAPSHOT_FAILED, null, e.getMessage());
  }

  /**
   * GC-bell format carrier: pinned {@code stat_startGC} (rts/Stats.c)
   * rings {@code debugBelch("\007")} once per GC when {@code -B} is set.
   * One BEL byte plus the C NUL terminator in a STATIC carrier (safe
   * span: {@code ErrorBelchOps.readCString} stops at the NUL); the
   * format has no conversion, so the message argument is never read,
   * but it must be non-null because the no-prefix/no-LF debug leg
   * refuses a null message.
   */
  private static final Addr GC_BELL_FORMAT = Addr.staticBytes(new byte[] {7, 0});

  /**
   * Run one stopped-world collection for {@code sched} and publish the staged
   * census when the semantic pass succeeds.
   *
   * <p>Call only with the world stopped at a GC safe point: the single-cap
   * owner at the BLOCK boundary first (the {@link WeakSnapshotTaker} /
   * {@link WeakTrace} contracts). {@code parked} is the BLOCK-boundary fiber
   * ({@link FiberState#BLOCKED} with a resume descriptor); anything else is
   * refused loudly by the pass gate and propagates. The epoch token closes in
   * a {@code finally} before return, so every exit path leaves the stopped-
   * world scope token-free.
   *
   * @throws NullPointerException when {@code sched} or {@code parked} is null
   * @throws IllegalStateException when the pass gate refuses {@code parked}
   */
  public static CollectResult collect(Scheduler sched, Fiber parked) {
    Objects.requireNonNull(sched, "ThreadCensus.collect scheduler");
    Objects.requireNonNull(parked, "ThreadCensus.collect parked");
    try (Epoch epoch = begin(sched)) {
      RootSnapshot snap;
      try {
        snap = WeakSnapshotTaker.take(sched);
      } catch (RootSnapshot.SnapshotFailedException e) {
        return snapshotFailedResult(e);
      }
      epoch.bind(snap);
      WeakTrace.PassResult pass = WeakTrace.runPass(parked, snap);
      if (pass.aborted) {
        return new CollectResult(Outcome.ABORTED, pass, pass.abortReason);
      }
      if (!epoch.publish(pass)) {
        return staleResult(pass);
      }
      return publishedResult(pass);
    }
  }

  /**
   * Run one stopped-world collection for {@code sched} with runtime-closure
   * tracing enabled ({@link WeakTrace#runRuntimePass}). This is the
   * production {@code performGC} route: unlike {@link #collect}, the pass
   * traces {@code Thunk} environments, {@code ApStack} frames, and {@code
   * ContinuationCapture} saves instead of aborting on them, because the
   * serviced fiber's own registers and stack may hold unevaluated or
   * suspended closures at the yield safe point. The staged census publishes
   * exactly as in {@link #collect}. GC start rings the {@code -B} bell
   * exactly once here (pinned {@code stat_startGC}): after the snapshot
   * succeeds and the epoch binds, before the real pass runs, so a
   * snapshot refusal rings nothing.
   *
   * <p>Call only with the world stopped at a GC safe point, as in {@link
   * #collect}.
   *
   * @throws NullPointerException when {@code sched} or {@code parked} is null
   * @throws IllegalStateException when the pass gate refuses {@code parked}
   */
  public static CollectResult collectRuntime(Scheduler sched, Fiber parked) {
    Objects.requireNonNull(sched, "ThreadCensus.collectRuntime scheduler");
    Objects.requireNonNull(parked, "ThreadCensus.collectRuntime parked");
    try (Epoch epoch = begin(sched)) {
      RootSnapshot snap;
      try {
        snap = WeakSnapshotTaker.take(sched);
      } catch (RootSnapshot.SnapshotFailedException e) {
        return snapshotFailedResult(e);
      }
      epoch.bind(snap);
      // Pinned stat_startGC: ring the bell once per real GC, before the
      // pass runs. Only on this production route, only after a successful
      // snapshot and bind (a snapshot refusal above runs no pass and
      // rings nothing). No lock is held here: WeakSnapshotTaker released
      // RtsLock.LOCK and publish takes it only later; the debug leg
      // writes fd 2 verbatim (no prefix, no LF), draining C stdio first.
      if (RtsFlags.ringBell()) {
        ErrorBelchOps.debugBelch2(null, GC_BELL_FORMAT, GC_BELL_FORMAT);
      }
      IdentityHashMap<Fiber, Integer> ownerIndex =
          new IdentityHashMap<>(snap.fibers().size() * 2 + 1);
      for (int i = 0; i < snap.fibers().size(); i++) {
        ownerIndex.putIfAbsent(snap.fiberOwners().get(i), i);
      }
      WeakTrace.PassResult pass = WeakTrace.runRuntimePass(parked, snap, ownerIndex);
      if (pass.aborted) {
        return new CollectResult(Outcome.ABORTED, pass, pass.abortReason);
      }
      if (!epoch.publish(pass)) {
        return staleResult(pass);
      }
      return publishedResult(pass);
    }
  }

  /**
   * Hard bound for every {@link #boundedThreadIds} snapshot: one call never
   * returns (and never allocates for) more than this many holders, however
   * large the caller's limit. Large enough to serve every realistic
   * {@code listThreads#} census; small enough that a single call cannot OOM
   * the carrier on a pathological limit.
   */
  public static final int MAX_CENSUS_SNAPSHOT = 4096;

  /**
   * Bounded {@code listThreads#} snapshot: the first {@code min(limit,
   * MAX_CENSUS_SNAPSHOT)} census-eligible holders in spawn order as a fresh
   * array. Canonical holders ({@link ThreadId#forFiber} identity); later
   * spawns never affect a returned array; DONE fibers appear while eligible,
   * exactly as in {@code listThreads#}. Never returns null or null
   * elements; an empty census yields an empty array.
   *
   * @throws NullPointerException when {@code sched} is null
   * @throws IllegalArgumentException when {@code limit <= 0}
   */
  public static ThreadId[] boundedThreadIds(Scheduler sched, int limit) {
    Objects.requireNonNull(sched, "ThreadCensus.boundedThreadIds scheduler");
    if (limit <= 0) {
      throw boundedLimit(limit);
    }
    int capped = limit > MAX_CENSUS_SNAPSHOT ? MAX_CENSUS_SNAPSHOT : limit;
    Object[] full = sched.threadIdSnapshot();
    int n = full.length > capped ? capped : full.length;
    ThreadId[] out = new ThreadId[n];
    for (int i = 0; i < n; i++) {
      out[i] = (ThreadId) full[i];
    }
    return out;
  }

  /**
   * Codegen entry: bound the running fiber's scheduler census to {@code
   * min(limit, MAX_CENSUS_SNAPSHOT)} holders in spawn order.
   *
   * @throws NullPointerException when {@code current} is null
   * @throws IllegalStateException when {@code current} names no scheduler
   * @throws IllegalArgumentException when {@code limit <= 0}
   */
  public static ThreadId[] boundedThreadIds(Fiber current, int limit) {
    Objects.requireNonNull(current, "ThreadCensus.boundedThreadIds fiber");
    Scheduler sched = current.scheduler;
    if (sched == null) {
      throw noScheduler(current.id);
    }
    return boundedThreadIds(sched, limit);
  }

  /** Cold limit refusal: see the class B3 note. Message verbatim. */
  private static IllegalArgumentException boundedLimit(int limit) {
    return new IllegalArgumentException(
        "ThreadCensus.boundedThreadIds: limit " + limit + " must be positive");
  }

  /** Cold scheduler refusal: see the class B3 note. Message verbatim. */
  private static IllegalStateException noScheduler(long fiberId) {
    return new IllegalStateException(
        "ThreadCensus.boundedThreadIds: fiber " + fiberId + " has no scheduler");
  }

  /**
   * Open a single-use census epoch for {@code sched}. Opening supersedes any
   * earlier un-published epoch for the scheduler: only the latest generation
   * can publish.
   *
   * @throws NullPointerException when {@code sched} is null
   */
  public static Epoch begin(Scheduler sched) {
    Objects.requireNonNull(sched, "ThreadCensus.begin scheduler");
    return new Epoch(sched, sched.censusOpenEpoch());
  }

  /**
   * Single-use scheduler epoch token, bound to one snapshot, owned by one
   * stopped-world collection caller. Not thread-safe.
   */
  public static final class Epoch implements AutoCloseable {
    private final Scheduler scheduler;
    private final long generation;
    private RootSnapshot bound;
    private boolean consumed;
    private boolean closed;

    private Epoch(Scheduler scheduler, long generation) {
      this.scheduler = scheduler;
      this.generation = generation;
    }

    /** The scheduler this epoch publishes to. */
    public Scheduler scheduler() {
      return scheduler;
    }

    /** This epoch's generation. Only the scheduler's latest publishes. */
    public long generation() {
      return generation;
    }

    /**
     * Bind this epoch to the snapshot the pass will run (or ran) over.
     * Exactly one bind per epoch. Every captured owner must be owned by this
     * epoch's scheduler; anything else fails closed without binding.
     *
     * @throws NullPointerException when {@code snap} is null
     * @throws IllegalStateException when already bound, consumed, or closed
     * @throws IllegalArgumentException when the snapshot captures a fiber of
     *     another scheduler (wrong scheduler)
     */
    public void bind(RootSnapshot snap) {
      Objects.requireNonNull(snap, "ThreadCensus.bind snapshot");
      if (closed || consumed) {
        throw new IllegalStateException("ThreadCensus.bind: epoch closed or consumed");
      }
      if (bound != null) {
        throw new IllegalStateException("ThreadCensus.bind: epoch already bound");
      }
      for (Fiber f : snap.fiberOwners()) {
        if (f == null || f.scheduler != scheduler) {
          throw new IllegalArgumentException(
              "ThreadCensus.bind: snapshot captures a fiber of another scheduler");
        }
      }
      bound = snap;
    }

    /**
     * Publish {@code result}'s staged census evidence to this epoch's
     * scheduler. Single-use: every call consumes the token whether it
     * publishes or not. Publishes only when the token is live, bound, of the
     * scheduler's latest generation, and the result is a successful pass whose
     * evidence is tied to the bound snapshot; every other case (unbound,
     * aborted, missing evidence, wrong snapshot, superseded or consumed
     * epoch) returns {@code false} and preserves the old eligibility. The
     * generation check and the eligibility update are atomic under {@link
     * RtsLock#LOCK}; evidence validation never mutates.
     *
     * @return {@code true} exactly when the census changed
     * @throws NullPointerException when {@code result} is null
     */
    public boolean publish(WeakTrace.PassResult result) {
      Objects.requireNonNull(result, "ThreadCensus.publish result");
      if (consumed || closed) {
        return false;
      }
      consumed = true;
      if (bound == null || result.aborted) {
        return false;
      }
      if (result.censusSnapshot() != bound) {
        return false;
      }
      boolean[] retained = result.censusRetainedCopy();
      if (retained == null) {
        return false;
      }
      return scheduler.censusPublish(generation, bound, retained);
    }

    /**
     * Cancel this epoch (idempotent). A closed epoch never publishes. Call in
     * a {@code finally} before leaving the stopped-world scope.
     */
    @Override
    public void close() {
      closed = true;
    }
  }
}
