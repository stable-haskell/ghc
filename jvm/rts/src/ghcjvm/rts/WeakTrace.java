// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.IdentityHashMap;
import java.util.List;

/**
 * Haskell semantic-reachability pass with weak-pointer deaths.
 *
 * <p>Fixed-point port of the two spike passes: the key-conditioned
 * value-plus-finalizer iteration with deferred clear
 * ({@code SemanticPass}: a weak's value and finalizer are traced only while
 * its key is marked, and clearing runs only against the final mark set), and
 * the joint wait/weak iteration ({@code DeadlockPass}: wait edges and weak
 * activation iterate together until neither marks anything new). There is no
 * defect framework and no permanent all-object registry: the pass walks from
 * the frozen {@link RootSnapshot} over identity visitors under a per-pass
 * resource {@link Budget} (edge, queue, object, and wall bounds frozen from
 * the snapshot and the JVM heap, each checked before the transition it
 * guards). Fixed-point rounds are reported as an observation, never refused
 * (ADR 0019 §3).
 *
 * <p>Entry is allowed only at a dispatcher {@link Abi#BLOCK} boundary with a
 * resume point: {@link #runPass} requires a {@link FiberState#BLOCKED} fiber
 * whose {@code next} is a resume descriptor (RC-2) and refuses anything else
 * loudly. The coordinator wires the call and supplies a snapshot whose fibers
 * all sit at semantic safe points.
 *
 * <p>Reachability rules:
 * <ul>
 *   <li>Typed semantic roots: fiber live registers and live stack slots,
 *       resume copies, delivery exceptions, stable-pointer referents, CAF
 *       cells, statics, RTS roots, inbox delivery exceptions, inbox
 *       target/sender fibers, in-flight handoff slots, S-6 ThreadId-kept
 *       fibers, and the native table. Payload edges are typed per closure
 *       ({@code Con} shapes, {@code Pap} refs, {@code MutVar}/{@code HsArray}/
 *       {@code TVar} contents, {@code MVar} full value, {@code FrameSnap}
 *       refs, {@code HsException} payloads, raise closures, stable-pointer
 *       referents, native {@code Addr} backing). Valid absent edges (nullable
 *       cells/slots, {@code STM_RETRY} with a null payload) are skipped; a
 *       null in a required reference position aborts explicitly (M3).
 *   <li>{@code INDIRECTION} thunks are followed, never entered: the published
 *       payload is traced strongly. Unevaluated and blackholed thunks carry
 *       environments this pass cannot read (U-THUNK-ENV), so they abort the
 *       pass instead of guessing. Weak-key liveness is canonical through
 *       settled chains: a settled-thunk key is live when any payload along
 *       its chain is marked.
 *   <li>{@code Weak} wrappers are leaves in the value trace (their fields are
 *       never strong edges) and death candidates in the weak iteration. The
 *       canonical {@link Weak#DUMMY} sentinel is a recognized leaf: a valid
 *       dead-deref pass never aborts on it.
 *   <li>Compact-region retention (Goal 0028 seam): a copied {@code Con}
 *       keeps its owning region carrier through the copy-written {@code
 *       compactOwner} edge; a reached region keeps its attached {@code
 *       CompactGraphStorage}, and reached storage keeps the region plus
 *       every member. One reachable member therefore retains the whole
 *       region. Bare carriers and unattached regions are classified leaves,
 *       never aborts; the weak-keyed attach routing is never a root.
 *   <li>Leaves are exact shapes with field validation (H6-field): {@code
 *       Info}/{@code Code} validate captures (any unclassified guest capture
 *       aborts before deaths; R3-R3 admits only the exact known generated
 *       {@code infos}/{@code imports}/{@code cons} descriptor tables,
 *       per-slot-validated code-free {@code papDescriptors}, and
 *       {@code papRepTemplates} layout templates, with
 *       real statics rooted separately through the snapshot; the exact
 *       {@code AdjustorTerminalCode} shape admits only its own {@code Info}
 *       descriptors and administrative buffers, with guest captures rooted
 *       solely by live stack slots), JDK value types
 *       and exact no-ref shapes stay leaves, and administrative captures
 *       ({@code Fiber}, {@code WaitEdge},
 *       {@code Message}, scheduler/capability bookkeeping, stable names, and
 *       siblings) abort explicitly instead of silently dropping edges.
 *       {@code ADMIN_ONLY} storage is never traced and never confers liveness.
 *       Sparks are weak: recorded in the snapshot, never marked.
 *   <li>Anything else fails closed: unknown or unsupported values abort the
 *       pass with zero deaths and no clears.
 * </ul>
 *
 * <p>Deaths are claimed with the single-winner {@code LIVE -> DEAD} CAS after
 * the fixed point completes (deferred clear). Each death freezes its triple
 * and C backing into an immutable {@link Death} delivery root before the
 * registry release, publishes the Death record (with its Haskell action) for
 * coordinator scheduling ahead of the synchronous newest-first C finalizers,
 * and clears the holder fields at this safe point. An abort or a budget
 * breach performs zero deaths and clears nothing.
 *
 * <p>Candidates arrive stripe by stripe from the intrusive registry (no
 * global order is assumed); finalizer-free deaths carry no C-finalizer
 * backing (the record maps it to an immutable empty list) and the ephemeron
 * {@code key -> value} edge is still propagated while the key is live, so
 * {@code deRefWeak#} observes the same {@code LIVE -> DEAD} transitions.
 *
 * <p>Note [Weak Drain Invalid-Finalizer Abort]
 * <p>A C finalizer admitted at attach time can fail validation at pass time:
 * the admission predicate re-reads {@code ghcjvm.allowUserFfi} live, so a
 * flag drift between {@code addCFinalizerToWeak#} and the pass (or any
 * future admission/validation skew) turns a once-valid entry invalid. The
 * commit phase therefore pre-validates every death candidate before the
 * first claim, and a refusal is a fail-closed pass abort (zero deaths,
 * zero clears, hard-cap bookkeeping runs), never an exception past {@code
 * notePass}: escaping would skip the pass bookkeeping, leave the owed pass
 * pending, and stall the coordinator idle retry behind an ever-failing pass
 * whose hard-cap arm never engages. The per-weak static validator still
 * throws (D-099 unit contract); only the drive converts the batch refusal
 * into an abort. The explicit {@code finalizeWeak#} path keeps its
 * pre-claim throw with the weak left LIVE.
 *
 * <p>Note [Blocked-fiber stacks stay roots for weak liveness]
 * <p>Upstream GHC keeps a weak alive while its key is reachable from any
 * live thread's stack, including a thread blocked in {@code takeMVar} on an
 * MVar reachable only from its own stack (testsuite
 * {@code concurrent/should_run/T7970}: the main thread blocks, the weak on
 * its {@code IORef} stays alive across the {@code BlockedIndefinitely}
 * catch, and no finalizer runs). The phase-A fixed point below cannot see
 * that shape: a {@code CONDITIONAL} waiter is retained only once its wait
 * resource is already marked, and a self-reachable (empty, stack-held) MVar
 * never is, so the waiter's stack contents stay unmarked and the weak dies
 * early (spurious Haskell finalizer plus dead {@code deRefWeak#}).
 * <p>The pass therefore runs in two phases. Phase A is the unchanged joint
 * wait/weak fixed point whose retention bitmap is the deadlock oracle: it
 * alone decides {@code wakeDeadlockedFibers} / idle-walk delivery, so a
 * self-reachable waiter stays census-unretained and still receives
 * {@code BlockedIndefinitely}. Phase B then traces every non-{@code DONE}
 * fiber's stack contents as additional weak-key roots (under the latched
 * {@link TraceCtx#freezeRetention}, so retention writes are no-ops) and
 * iterates weak activation to a fixed point. Weak-key liveness additionally
 * sees every blocked fiber's stack; the census bitmap handed to {@link
 * PassResult} stays exactly the phase-A fixed point.
 * <p>Phase B traces stack contents only, never the aliased label: the
 * label is a conditional edge source, never a pass root (ADR 0023 H3), so
 * a label keyed weak on a merely blocked waiter still dies even though
 * the waiter's stack slots stay live, and a holder reached solely through
 * Phase-B tracing marks contents without rooting its label. Genuine
 * Phase-A marking, reached DONE holders, and authentic-retired terminal
 * labels keep their existing label semantics unchanged.
 * <p>INV-STACK-001: both phases walk one explicit deque per trace; the Java
 * stack is never load-bearing. INV-RTS-001/002: scheduling, masking, and
 * {@code throwTo} delivery are untouched; only the mark set (never the
 * delivery decision) gains phase-B roots. INV-HEAP-002: the owner index
 * stays administrative, never a semantic root. {@code DONE} fibers still
 * contribute nothing in either phase, and unrooted keys still die, so the
 * repair cannot over-retain.
 *
 * <p>Note [Blackhole owner alone cannot retain a conditional fiber]
 * <p>A reached runtime thunk offers its {@code blackholeOwner} as a
 * maintenance edge so the evaluating fiber's contents stay traced while
 * the hole is live. That edge is administrative (INV-HEAP-002), never a
 * semantic root: when the owner is a {@code CONDITIONAL} fiber (blocked
 * behind wait edges whose resources may be unreachable), the edge alone
 * must not seed phase-A retention (otherwise a CAF blackholed by a
 * fiber blocked in {@code takeMVar} on a self-reachable MVar (upstream
 * {@code T15349} {@code mfix} shape) is census-retained forever, the
 * idle walk skips it, and {@code BlockedIndefinitely} is never delivered
 * (root-idle fault instead)). The guard therefore fires the owner edge
 * only for non-{@code CONDITIONAL} owners. {@code STRONG} /
 * {@code ALWAYS_LIVE} owners are independently rooted in
 * {@link #traceRoots} regardless; a {@code CONDITIONAL} fiber is still
 * retained through its own wait edge once the resource is marked, still
 * marked via inbox / strong-{@code ThreadId} roots, and its stack
 * contents are still traced for weak-key liveness in phase B (the latch
 * above), so no liveness outside this one seeding path changes.
 * See Note [Blocked-fiber stacks stay roots for weak liveness].
 */
public final class WeakTrace {
  /**
   * Per-class reflected field cache so reachability scans do not repeatedly
   * call {@code getDeclaredFields()} and {@code setAccessible(true)}. The
   * cached arrays are never mutated by the tracer; {@code setAccessible}
   * persists on the cached {@code Field} objects, so each class pays
   * reflection once per process. Retained by {@code ClassValue} semantics:
   * entries are collected with their class.
   */
  private static final ClassValue<java.lang.reflect.Field[]> REFLECTED_FIELDS =
      new ClassValue<>() {
        @Override
        protected java.lang.reflect.Field[] computeValue(Class<?> type) {
          java.lang.reflect.Field[] fields = type.getDeclaredFields();
          try {
            java.lang.reflect.AccessibleObject.setAccessible(fields, true);
          } catch (RuntimeException e) {
            // Leave per-field setAccessible to the use sites (fail-closed).
          }
          return fields;
        }
      };

  /**
   * Note [Weak null-candidate fail-closed abort]
   *
   * <p>The registry snapshot handed to {@link #drive} is built under the
   * stripe monitors from live intrusive links, so it never contains {@code
   * null} on production paths. The seam below still defends the commit
   * phase: a {@code null} candidate currently NPEs mid-selection or
   * mid-activation, escaping past {@link Weak#notePass} exactly like the
   * pre-fix invalid-finalizer throw did — skipping pass bookkeeping and
   * stalling the coordinator idle retry behind an ever-pending pass. The
   * drive therefore runs this allocation-free, enqueue-free pointer scan
   * first: a {@code null} element aborts fail-closed with zero deaths
   * (every weak stays LIVE, hard-cap bookkeeping runs), and a {@code
   * null} list stays a programming error. Package-visible so the RTS
   * triad exercises the arm directly as its failing-first seam.
   */
  static void checkNoNullCandidates(List<Weak> weaks) {
    if (weaks == null) {
      throw new NullPointerException("WeakTrace null candidate list");
    }
    for (Weak w : weaks) {
      if (w == null) {
        throw new UnsupportedRootException("null weak candidate in registry snapshot");
      }
    }
  }

  /**
   * Per-pass resource budget, frozen before the first transition. Every bound
   * is checked <em>before</em> the transition it guards: the wall deadline
   * before every root, dequeue, edge, round, key-walk hop, selection, scan
   * unit, and the pre-commit reservation; the edge and queue bounds before
   * every enqueue; the edge bound before every key-walk hop, selection
   * examination, and scan unit (R3-R1, R4-scan); the object bound before every
   * mark. Claim cost for ALL deaths plus the wall deadline is reserved before
   * the first CAS (R4-commit); after that checkpoint the commit loop performs
   * no structured budget-abort. A breach aborts the pass with zero deaths.
   *
   * <p>Provenance (owner interim; ADR 0019 reserves the authoritative freeze
   * for the native capture under Goal 0027): {@link #deriveBudget} measures
   * this pass's own root slots plus registry candidates as the floor and
   * scales the headroom from {@link Runtime#maxMemory} (the test envelope is
   * {@code -Xmx1g}), so no fixed spike count survives here.
   */
  public static final class Budget {
    /** Distinct marked objects allowed. */
    public final long maxObjects;
    /**
     * Edge-enqueue attempts allowed. Duplicate edges count: they cost trace
     * time even when they skip the queue.
     */
    public final long maxEdges;
    /** Queued-but-unprocessed references allowed. */
    public final int maxQueue;
    /** {@link System#nanoTime} deadline for the pass. */
    public final long deadlineNanos;

    public Budget(long maxObjects, long maxEdges, int maxQueue, long deadlineNanos) {
      if (maxObjects < 0 || maxEdges < 0 || maxQueue < 0) {
        throw new IllegalArgumentException("negative pass budget");
      }
      this.maxObjects = maxObjects;
      this.maxEdges = maxEdges;
      this.maxQueue = maxQueue;
      this.deadlineNanos = deadlineNanos;
    }
  }

  /** Mutable per-pass ledger against a frozen {@link Budget}. */
  private static final class Ledger {
    private final Budget budget;
    private long edges;

    Ledger(Budget budget) {
      this.budget = budget;
    }

    void beforeRoot() {
      checkWall();
    }

    void beforeRound() {
      checkWall();
    }

    void beforeDequeue() {
      checkWall();
    }

    void beforeMark(int markedSize) {
      checkWall();
      if ((long) markedSize >= budget.maxObjects) {
        throw markBudgetFailure(budget);
      }
    }

    void beforeEdge(int queueSize) {
      checkWall();
      if (edges >= budget.maxEdges) {
        throw edgeBudgetFailure(budget);
      }
      if ((long) queueSize >= (long) budget.maxQueue) {
        throw queueBudgetFailure(budget);
      }
      edges++;
    }

    /**
     * R3-R1: one canonical-key chain hop (settled-thunk payload follow). The
     * walk enqueues nothing, so only the wall and edge budgets guard it; the
     * check runs before the payload read it guards. A breach aborts the pass
     * with zero deaths, before any claim or clear.
     */
    void beforeKeyHop() {
      checkWall();
      if (edges >= budget.maxEdges) {
        throw keyWalkBudgetFailure(budget);
      }
      edges++;
    }

    /**
     * R3-R1: one death-candidate examination in the selection phase. Runs
     * before the candidate's key test, so an exhausted budget aborts before
     * any claim or clear.
     */
    void beforeSelect() {
      checkWall();
      if (edges >= budget.maxEdges) {
        throw selectBudgetFailure(budget);
      }
      edges++;
    }

    /**
     * R4-scan: one offer()-bypassing scan unit (an HsArray slot, a FrameSnap
     * slot, a reflected Code field, or an Object[] capture element). The walk
     * enqueues nothing by itself, so only the wall and edge budgets guard it;
     * the check runs before the slot/field/element read it guards. A breach
     * aborts the pass with zero deaths, before any claim or clear.
     */
    void beforeScan() {
      checkWall();
      if (edges >= budget.maxEdges) {
        throw scanBudgetFailure(budget);
      }
      edges++;
    }

    /**
     * R4-commit: reserve ALL claim cost plus the wall deadline before the
     * first CAS. Runs once after selection, before the committing loop; an
     * exhausted budget aborts before any claim or clear. After this checkpoint
     * the commit loop performs no structured budget-abort (atomic commit).
     */
    void beforeCommit(int claims) {
      checkWall();
      if (claims < 0) {
        throw negativeClaimFailure(claims);
      }
      if (budget.maxEdges - edges < (long) claims) {
        throw claimBudgetFailure(budget);
      }
      edges += claims;
    }

    private void checkWall() {
      if (System.nanoTime() - budget.deadlineNanos >= 0) {
        throw new UnsupportedRootException("wall budget exceeded");
      }
    }

    /*
     * Note [B3 Ledger Cold Budget Refusals]
     * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
     * Every budget-abort message construction is a cold static thrower, so
     * the per-mark/edge/scan/commit guard bodies above carry no
     * `invokedynamic makeConcatWithConstants` and stay small enough for C2
     * to inline into the trace loop. Behavior-identical: same exception
     * class, same message text, same throw site order; the guards still run
     * before the transition they protect. Zero new flags, zero workload
     * identity (INV-QUAL-006).
     */

    private static UnsupportedRootException markBudgetFailure(Budget budget) {
      return new UnsupportedRootException("mark budget " + budget.maxObjects + " exceeded");
    }

    private static UnsupportedRootException edgeBudgetFailure(Budget budget) {
      return new UnsupportedRootException("edge budget " + budget.maxEdges + " exceeded");
    }

    private static UnsupportedRootException queueBudgetFailure(Budget budget) {
      return new UnsupportedRootException("queue budget " + budget.maxQueue + " exceeded");
    }

    private static UnsupportedRootException keyWalkBudgetFailure(Budget budget) {
      return new UnsupportedRootException(
          "key-walk edge budget " + budget.maxEdges + " exceeded");
    }

    private static UnsupportedRootException selectBudgetFailure(Budget budget) {
      return new UnsupportedRootException(
          "selection edge budget " + budget.maxEdges + " exceeded");
    }

    private static UnsupportedRootException scanBudgetFailure(Budget budget) {
      return new UnsupportedRootException(
          "scan edge budget " + budget.maxEdges + " exceeded");
    }

    private static UnsupportedRootException claimBudgetFailure(Budget budget) {
      return new UnsupportedRootException(
          "claim edge budget " + budget.maxEdges + " exceeded");
    }

    private static IllegalArgumentException negativeClaimFailure(int claims) {
      return new IllegalArgumentException("negative claim reservation " + claims);
    }
  }

  private WeakTrace() {}

  /** Internal fail-closed signal; {@link #runPass} converts it to an abort. */
  static final class UnsupportedRootException extends RuntimeException {
    private static final long serialVersionUID = 1L;

    UnsupportedRootException(String detail) {
      super(detail);
    }
  }

  /**
   * One claimed death: the wrapper plus its frozen triple and C backing for
   * scheduling. Immutable delivery roots, transferred before registry release:
   * the coordinator schedules {@link #action} on an RTS fiber and the C list
   * (with its {@code Addr} owners) stays reachable through this record until
   * delivery completes.
   */
  public static final class Death {
    public final Weak weak;
    public final Object key;
    public final Object value;
    /** Haskell finalizer action, or {@code null} when there is none. */
    public final Object action;
    /** Newest-first C finalizers frozen at claim (immutable, possibly empty). */
    public final List<Weak.CFinalizer> cFinalizers;

    /**
     * @param cFinalizers ownership-transferred (stored as-is behind an
     *     unmodifiable wrapper: no defensive copy, so the caller must never
     *     write through its old alias afterwards), or {@code null} for none.
     *     The sole construction site ({@link Weak#claimPassDeath}) always
     *     passes a freshly built list, so no aliasing exists either way.
     */
    Death(
        Weak weak,
        Object key,
        Object value,
        Object action,
        List<Weak.CFinalizer> cFinalizers) {
      this.weak = weak;
      this.key = key;
      this.value = value;
      this.action = action;
      // B3: single-copy delivery backing. The incoming list is freshly built
      // by the single claimant (never shared, never re-read), so an
      // unmodifiable view is exactly as safe as the old defensive copy with
      // one fewer per-death array copy.
      this.cFinalizers =
          cFinalizers == null ? List.of() : java.util.Collections.unmodifiableList(cFinalizers);
    }
  }

  /** Pass outcome. Aborted passes have zero deaths and cleared nothing. */
  public static final class PassResult {
    public final boolean aborted;
    /** Abort reason, or {@code null} when the pass completed. */
    public final String abortReason;
    public final int rounds;
    public final int markedCount;
    public final int deaths;
    /** Immutable claimed deaths (empty when aborted). */
    public final List<Death> deathRecords;
    /**
     * M1 staged census evidence: the EXACT source snapshot this pass ran
     * over, or {@code null} when aborted. The snapshot's existing {@code
     * fiberOwners()} identity ordering parallels {@link #censusRetained}.
     * Package-private and immutable: the snapshot is frozen and the flags
     * below never escape except as a copy.
     */
    private final RootSnapshot censusSnapshot;
    /**
     * M1 staged census evidence: the final per-fiber semantic-retention
     * flags, parallel to the source snapshot's fibers, or {@code null}
     * when aborted. OWNERSHIP TRANSFER: the constructor takes the
     * drive-owned array as-is (no clone, no budget charge); the caller
     * surrenders all writes through its old alias after the handoff. The
     * array never escapes: this field is private-final and the only
     * accessor ({@link #censusRetainedCopy}) returns a defensive copy.
     */
    private final boolean[] censusRetained;

    /**
     * @param censusSnapshot the exact source snapshot this pass ran over,
     *     or {@code null} when aborted (the snapshot is frozen upstream).
     * @param censusRetained the drive-owned final retention bitmap,
     *     ownership-transferred (stored as-is: no clone, so the caller
     *     must never write through its old alias afterwards), or {@code
     *     null} when aborted. The reference is kept in a private-final
     *     field and never escapes except through the defensive-copy
     *     accessor {@link #censusRetainedCopy}.
     */
    PassResult(
        boolean aborted,
        String abortReason,
        int rounds,
        int markedCount,
        int deaths,
        List<Death> deathRecords,
        RootSnapshot censusSnapshot,
        boolean[] censusRetained) {
      this.aborted = aborted;
      this.abortReason = abortReason;
      this.rounds = rounds;
      this.markedCount = markedCount;
      this.deaths = deaths;
      this.deathRecords = deathRecords == null ? List.of() : List.copyOf(deathRecords);
      this.censusSnapshot = censusSnapshot;
      this.censusRetained = censusRetained;
    }

    /**
     * The exact source snapshot this pass ran over, or {@code null} when
     * aborted. Package-private M1 census evidence.
     */
    RootSnapshot censusSnapshot() {
      return censusSnapshot;
    }

    /**
     * Defensive copy of the final per-fiber retention flags, or {@code null}
     * when aborted. Package-private M1 census evidence.
     */
    boolean[] censusRetainedCopy() {
      return censusRetained == null ? null : censusRetained.clone();
    }
  }

  /**
   * Run one pass over a frozen snapshot. Entry discipline: {@code parked}
   * must be {@link FiberState#BLOCKED} with a resume descriptor in
   * {@code next} (RC-2). Anything else is refused loudly and no pass runs.
   * The pass runs under a budget frozen from the snapshot, the registry, and
   * the JVM heap (see {@link #deriveBudget}); fixed-point rounds are observed
   * in {@link PassResult#rounds}, never refused.
   */
  public static PassResult runPass(Fiber parked, RootSnapshot snap) {
    gate(parked, snap);
    List<Weak> weaks = Weak.snapshotRegistry();
    return drive(weaks, snap, deriveBudget(snap, weaks.size(), System.nanoTime()));
  }

  /** Test seam: run one pass under an explicit budget. */
  static PassResult runPass(Fiber parked, RootSnapshot snap, Budget budget) {
    gate(parked, snap);
    if (budget == null) {
      throw new NullPointerException("WeakTrace.runPass budget");
    }
    return drive(Weak.snapshotRegistry(), snap, budget);
  }

  /**
   * Runtime pass for the production {@code performGC} route ({@link
   * ThreadCensus#collectRuntime}): like {@link #runPass(Fiber,
   * RootSnapshot)}, but runtime closures ({@code Thunk} environments,
   * {@code ApStack} frames, {@code ContinuationCapture} saves) trace their
   * captured references instead of aborting the pass. The caller supplies
   * the snapshot's fiber-owner index (identity to snapshot index); when
   * {@code null} the pass builds it from the snapshot itself.
   */
  static PassResult runRuntimePass(
      Fiber parked, RootSnapshot snap, IdentityHashMap<Fiber, Integer> fiberOwnerIndex) {
    gate(parked, snap);
    List<Weak> weaks = Weak.snapshotRegistry();
    return drive(
        weaks, snap, deriveBudget(snap, weaks.size(), System.nanoTime()), true, fiberOwnerIndex);
  }

  private static void gate(Fiber parked, RootSnapshot snap) {
    if (parked == null || snap == null) {
      throw new NullPointerException("WeakTrace.runPass");
    }
    if (parked.state != FiberState.BLOCKED) {
      throw new IllegalStateException(
          "REFUSED: WeakTrace entry requires a BLOCKED fiber"
              + " (pass entry ONLY at Dispatcher BLOCK/ResumePoint)");
    }
    if (!Dispatcher.hasResumeNext(parked.next)) {
      throw new IllegalStateException(
          "REFUSED: WeakTrace entry requires a ResumePoint in f.next (RC-2)");
    }
  }

  /**
   * Freeze this pass's budget from measured resources. The floor counts this
   * pass's own root slots plus registry candidates, so a pass that cannot
   * even hold its roots is refused loudly; the headroom scales from the JVM
   * heap ({@code heap/4096} objects, {@code heap/512} edges: roughly 4 KiB of
   * auxiliary mark state per budgeted object, capping pass overhead near
   * {@code heap/64} with a mean fanout allowance of 8). The queue never needs
   * more than the object budget, and the wall allowance is 10 microseconds
   * per budgeted object above a one-second floor, far inside the 120-second
   * JVM envelope. Interim owner numbers; Goal 0027 freezes the authoritative
   * values from the native capture.
   */
  static Budget deriveBudget(RootSnapshot snap, int candidates, long startNanos) {
    long floor = countRoots(snap, candidates);
    long heap = Math.min(Runtime.getRuntime().maxMemory(), 1L << 40);
    if (heap <= 0) {
      heap = 1L << 30;
    }
    long maxObjects = floor + heap / 4096;
    long maxEdges = floor + heap / 512;
    int maxQueue = (int) Math.min(maxObjects, (long) Integer.MAX_VALUE - 8);
    long wallNanos = Math.max(1_000_000_000L, maxObjects * 10_000L);
    long deadline = startNanos + wallNanos;
    if (deadline < startNanos) {
      deadline = Long.MAX_VALUE;
    }
    return new Budget(maxObjects, maxEdges, maxQueue, deadline);
  }

  /** Count this pass's root slots plus registry-candidate grazes. */
  static long countRoots(RootSnapshot snap, int candidates) {
    long n = 0;
    for (RootSnapshot.FiberRoots fr : snap.fibers()) {
      n += (long) fr.rRegs.length + fr.totalLiveRefs;
      if (fr.resume != null) {
        n += fr.resume.refs.length;
      }
      n += 2;
      n += fr.pendingAsyncExceptions.size();
      n += fr.stmWatches.size();
      n += 2;
    }
    n += snap.stablePtrs().size();
    n += snap.cafs().size();
    n += snap.statics().size();
    n += snap.rtsRoots().size();
    n += snap.inboxExceptions().size();
    n += snap.inboxLiveFibers().size();
    n += snap.handoffs().size();
    n += snap.threadIdLiveFibers().size();
    n += snap.nativeFrames().size();
    n += snap.waits().size();
    n += 4L * candidates;
    // Labels and holder edges are loop-budgeted (offer/dequeue/mark), like
    // the other fixed per-fiber refs (next/raised): not pre-counted here.
    return n;
  }

  /**
   * Per-pass trace context: the frozen snapshot, the fiber-liveness flags
   * (the S-6 conditional-fiber fixed point), the semantic TSO-retention
   * flags (D3: execution-live implies retained; a reached DONE holder
   * retains without reviving execution), and the holder-edge index (exact
   * captured-fiber identity to snapshot index, D1: numeric ids restart per
   * scheduler and must never resolve retention). Built once in {@link
   * #drive}; the identity map is administrative (INV-HEAP-002), never a
   * semantic root.
   */
  private static final class TraceCtx {
    final RootSnapshot snap;
    final boolean[] fiberLive;
    final boolean[] fiberRetained;
    final IdentityHashMap<Fiber, Integer> fiberOwnerIndex;
    final boolean allowRuntimeClosures;
    boolean retainedDirty;
    /**
     * Phase-B latch. See Note [Blocked-fiber stacks stay roots for weak liveness]:
     * once set, content tracing no longer flips the deadlock-oracle retention
     * flags. The census bitmap (and every {@code wakeDeadlockedFibers} /
     * idle-walk decision downstream) is therefore exactly the phase-A fixed
     * point, while weak-key liveness additionally sees every blocked fiber's
     * stack.
     */
    boolean freezeRetention;

    TraceCtx(
        RootSnapshot snap,
        boolean[] fiberLive,
        boolean[] fiberRetained,
        IdentityHashMap<Fiber, Integer> fiberOwnerIndex,
        boolean allowRuntimeClosures) {
      this.snap = snap;
      this.fiberLive = fiberLive;
      this.fiberRetained = fiberRetained;
      this.fiberOwnerIndex = fiberOwnerIndex;
      this.allowRuntimeClosures = allowRuntimeClosures;
    }

    /** Drain the retention-delta flag into the fixed-point loop. */
    boolean takeRetainedDirty() {
      boolean d = retainedDirty;
      retainedDirty = false;
      return d;
    }
  }

  /**
   * Mark semantic TSO retention once; a fresh flip extends the fixed point.
   * Frozen once latched, so the census bitmap stays exactly the phase-A
   * fixed point. See Note [Blocked-fiber stacks stay roots for weak liveness].
   */
  private static void setRetained(TraceCtx ctx, int at) {
    if (ctx.freezeRetention) {
      return;
    }
    if (!ctx.fiberRetained[at]) {
      ctx.fiberRetained[at] = true;
      ctx.retainedDirty = true;
    }
  }

  private static PassResult drive(List<Weak> weaks, RootSnapshot snap, Budget budget) {
    return drive(weaks, snap, budget, false, null);
  }

  private static PassResult drive(
      List<Weak> weaks,
      RootSnapshot snap,
      Budget budget,
      boolean allowRuntimeClosures,
      IdentityHashMap<Fiber, Integer> ownerIndex) {
    IdentityHashMap<Object, Boolean> marked = new IdentityHashMap<>();
    Ledger ledger = new Ledger(budget);
    boolean[] fiberLive = new boolean[snap.fibers().size()];
    boolean[] fiberRetained = new boolean[snap.fibers().size()];
    IdentityHashMap<Fiber, Integer> fiberOwnerIndex =
        ownerIndex != null
            ? ownerIndex
            : new IdentityHashMap<>(snap.fibers().size() * 2 + 1);
    if (ownerIndex == null) {
      for (int i = 0; i < snap.fibers().size(); i++) {
        fiberOwnerIndex.putIfAbsent(snap.fiberOwners().get(i), i);
      }
    }
    TraceCtx ctx =
        new TraceCtx(snap, fiberLive, fiberRetained, fiberOwnerIndex, allowRuntimeClosures);
    // Programming-error null (like the entry gate above): thrown before the
    // pass region, never converted into an abort. A null *element* is a
    // corrupt candidate list and aborts fail-closed below instead.
    if (weaks == null) {
      throw new NullPointerException("WeakTrace null candidate list");
    }
    try {
      // See Note [Weak null-candidate fail-closed abort]: refuse a corrupt
      // candidate list before the fixed point, so the refusal still aborts
      // with zero deaths and pass bookkeeping instead of escaping past it.
      checkNoNullCandidates(weaks);
      traceRoots(ctx, marked, ledger);
      // Root-phase retention is visible to the mandatory first round; only
      // retention flipped DURING rounds extends the fixed point (stable
      // round counts for retention-free scenarios).
      ctx.takeRetainedDirty();
      int rounds = 0;
      boolean changed = true;
      while (changed) {
        rounds++;
        ledger.beforeRound();
        changed = false;
        for (RootSnapshot.Wait w : snap.waits()) {
          if (w.waiter < 0 || w.waiter >= fiberLive.length) {
            return abort(weaks, "wait edge with an unknown waiter index");
          }
          if (fiberLive[w.waiter]) {
            continue;
          }
          if (snap.fibers().get(w.waiter).state == FiberState.DONE) {
            continue;
          }
          if (w.fiberTarget >= 0) {
            if (w.fiberTarget >= fiberLive.length) {
              return abort(weaks, "wait edge with an unknown fiber target index");
            }
            if (fiberLive[w.fiberTarget]) {
              markFiber(ctx, w.waiter, marked, ledger);
              changed = true;
            }
            continue;
          }
          if (marked.containsKey(w.resource)) {
            markFiber(ctx, w.waiter, marked, ledger);
            changed = true;
          }
        }
        changed |= activateWeaksAgainst(weaks, marked, ledger, ctx);
        changed |= ctx.takeRetainedDirty();
      }
      // Phase B. See Note [Blocked-fiber stacks stay roots for weak liveness].
      // Latch the deadlock-oracle retention flags, then trace every non-DONE
      // fiber's stack contents as additional weak-key roots and iterate weak
      // activation to a fixed point. Wait edges are NOT
      // re-walked here (their retention effect is phase-A-only by the latch);
      // transitive liveness through reached holders still flows via
      // traceStrong's holder edge, which marks contents without flipping
      // retention once latched. Budget guards still apply: a breach aborts
      // with zero deaths like any other pass failure.
      ctx.freezeRetention = true;
      ctx.takeRetainedDirty();
      for (int i = 0; i < snap.fibers().size(); i++) {
        if (!ctx.fiberLive[i] && snap.fibers().get(i).state != FiberState.DONE) {
          traceFiberContents(ctx, i, marked, ledger);
        }
      }
      boolean liveChanged = true;
      while (liveChanged) {
        ledger.beforeRound();
        liveChanged = activateWeaksAgainst(weaks, marked, ledger, ctx);
      }
      ArrayList<Weak> deaths = new ArrayList<>();
      for (Weak w : weaks) {
        if (w.stateAcquire() != Weak.LIVE) {
          continue;
        }
        // R3-R1: the selection budget gate runs before the key test, so an
        // exhausted budget aborts before any claim or clear.
        ledger.beforeSelect();
        if (!isKeyLive(w.key(), marked, ledger, ctx)) {
          deaths.add(w);
        }
      }
      // M3: pre-sized outputs (publishing grows nothing) plus the atomic
      // pre-staged claim (every allocation before the winning CAS, so
      // allocation failure leaves LIVE and never orphans claimed work).
      // M1 census staging: transfer ownership of the final retention
      // bitmap into the PassResult (no clone, no scan, no charge), so the
      // pre-commit reservation below sees the exact pre-M1 ledger. Sound:
      // the array is allocated wholly inside drive, shared only with the
      // private per-pass TraceCtx, and never written after the
      // fixed-point/selection phases complete above (the only write site
      // is setRetained, reached solely from the root trace and the
      // fixed-point loop; selection only reads via isKeyLive). Phase-B
      // content tracing above also reaches only setRetained, which the
      // freezeRetention latch turns into a no-op, so the handoff still sees
      // the exact phase-A bitmap. Nothing
      // below (commit reservation, claim, sweep, C finalizers, registry
      // release) writes through the old alias. OBLIGATION on future
      // edits: no write to fiberRetained/ctx.fiberRetained may be added
      // after this handoff.
      boolean[] censusRetained = fiberRetained;
      // R4-commit: reserve ALL claim cost plus the wall deadline before the
      // FIRST CAS; after this checkpoint the commit loop performs no
      // structured budget-abort.
      ArrayList<Weak> claimed = new ArrayList<>(deaths.size());
      ArrayList<Death> records = new ArrayList<>(deaths.size());
      ledger.beforeCommit(deaths.size());
      // D-099: pre-validate every dead weak's C finalizers BEFORE the claiming
      // loop, so an invalid finalizer in a multi-weak batch aborts before ANY
      // weak is claimed (no lost Haskell Death record). A validation refusal
      // is a fail-closed pass abort (zero deaths, every weak stays LIVE with
      // its triple intact, hard-cap bookkeeping runs), never an exception
      // past notePass: the admission predicate is re-read live
      // (ghcjvm.allowUserFfi), so a flag drift between attach and pass must
      // not escape the pass gate and stall the idle retry behind an
      // ever-pending pass. See Note [Weak Drain Invalid-Finalizer Abort].
      try {
        for (Weak w : deaths) {
          w.validateCFinalizers();
        }
      } catch (IllegalStateException e) {
        return abort(weaks, e.getMessage());
      }
      for (Weak w : deaths) {
        Death d = Weak.claimPassDeath(w);
        if (d == null) {
          continue;
        }
        claimed.add(w);
        records.add(d);
      }
      // Delivery roots (Death records with triple + C backing) are transferred
      // above, before this registry release. Sweep, publish the PassResult
      // (with every Death record and Haskell action) BEFORE the C downcalls
      // below, then run the C finalizers newest-first through the narrow
      // dispatchers.
      Weak.sweepDead(claimed);
      int liveSize = Weak.snapshotRegistry().size();
      // Note [Weak trigger baseline counts claimed deaths]
      // ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      // The trigger baseline is the registry size this pass started from
      // (live survivors plus claimed deaths), exactly the candidate count
      // the abort path passes. Baselineing on post-sweep live size alone
      // reset the trigger to TRIGGER_MIN after every mass-death pass, so
      // a high-churn ForeignPtr loop (fptr02: 1M discarded
      // newForeignPtrs) ran a full stopped-world trace every ~256
      // allocations and timed out. With the pre-pass size as baseline the
      // threshold (max(TRIGGER_MIN, 2*baseline)) doubles per pass, so
      // pass spacing grows exponentially while the registry stays bounded
      // by the hard cap. No liveness semantics change: only when the
      // next owed pass is recorded.
      Weak.notePass(false, liveSize + claimed.size());
      PassResult result = new PassResult(
          false, null, rounds, marked.size(), claimed.size(), records, snap, censusRetained);
      // D-164: the claimed Death records and their Haskell actions are
      // published above, ahead of the C downcalls, so a throwing finalizer
      // can never drop them; per-finalizer containment inside
      // runCFinalizers keeps every remaining C finalizer running.
      // Cf. Scheduler's finalizer-swallow: a dead weak's action never kills
      // its neighbors.
      for (Death d : records) {
        try {
          Weak.runCFinalizers(d.cFinalizers);
        } catch (RuntimeException ignored) {
          // D-164: defense in depth — per-finalizer containment inside
          // runCFinalizers already kept every remaining finalizer running;
          // the published records above still reach the coordinator.
        }
      }
      return result;
    } catch (UnsupportedRootException e) {
      return abort(weaks, e.getMessage());
    }
  }

  private static PassResult abort(List<Weak> weaks, String reason) {
    Weak.notePass(true, weaks.size());
    return new PassResult(true, reason, 0, 0, 0, List.of(), null, null);
  }

  /**
   * Canonical weak-key liveness: a settled ({@code INDIRECTION}) thunk key is
   * the same Haskell value as its payload, so the key is live when the key
   * itself or any payload along the settled chain is marked. A key whose only
   * payload root is marked therefore keeps the weak (and activates its
   * value/finalizer); an unmarked chain dies. Cycles and null payloads stop
   * the chase and fall back to the marked-set test. R3-R1: every chain hop is
   * ledger-guarded before its payload read, so an exhausted budget aborts the
   * pass with zero deaths instead of walking unbilled.
   */
  static boolean isKeyLive(
      Object key, IdentityHashMap<Object, Boolean> marked, Ledger ledger, TraceCtx ctx) {
    if (key instanceof ThreadId t) {
      // D3 (native parity: a ThreadId# key IS the TSO pointer) under the
      // frozen-snapshot rule (See Note [ThreadId Lifetime Retirement] in
      // ThreadId): this pass decides from the immutable snapshot, never
      // from the holder's live `retired` flag. The snapshot carries no
      // lifetime, so generation identity here is captured-fiber identity
      // plus the frozen id. When the snapshot names this exact generation
      // it predates any later retirement/recycle, and liveness is the
      // frozen retention flag (execution-live or retained-DONE) even if
      // the live holder has since retired. When the snapshot names a
      // replacement generation instead, only a genuine authentic-retired
      // holder resolves to death — never crediting the replacement
      // occupant through the old weak key. A captured mismatch that is not
      // authentic-retired (forged duplicate, retired flag set by hand)
      // aborts fail-closed like the holder edge; an uncaptured holder
      // resolves to death (D3: no retention was ever established).
      Integer at = ctx.fiberOwnerIndex.get(t.fiber);
      if (at != null && ctx.snap.fibers().get(at).fiberId == t.id) {
        return ctx.fiberRetained[at];
      }
      if (t.isAuthenticRetiredFor(t.fiber)) {
        return false;
      }
      if (at == null) {
        return false;
      }
      throw new UnsupportedRootException(
          "ThreadId key id/fiber mismatch for captured fiber id " + t.id);
    }
    Object cur = key;
    IdentityHashMap<Object, Boolean> seen = null;
    while (true) {
      if (marked.containsKey(cur)) {
        return true;
      }
      if (!(cur instanceof Thunk t) || t.stateAcquire() != Thunk.INDIRECTION) {
        return false;
      }
      ledger.beforeKeyHop();
      Object payload;
      try {
        payload = t.payload();
      } catch (RuntimeException e) {
        return false;
      }
      if (payload == null || payload == cur) {
        return false;
      }
      if (seen == null) {
        seen = new IdentityHashMap<>();
        seen.put(cur, Boolean.TRUE);
      }
      if (seen.put(payload, Boolean.TRUE) != null) {
        return marked.containsKey(payload);
      }
      cur = payload;
    }
  }

  private static void traceRoots(
      TraceCtx ctx, IdentityHashMap<Object, Boolean> marked, Ledger ledger) {
    for (StableTable.StablePtr sp : ctx.snap.stablePtrs()) {
      if (sp == null) {
        throw new UnsupportedRootException("null StablePtr entry");
      }
      if (sp.referent == null) {
        throw new UnsupportedRootException("StablePtr with a null referent");
      }
      traceStrong(sp.referent, marked, ledger, ctx);
    }
    for (Object o : ctx.snap.cafs()) {
      traceStrong(o, marked, ledger, ctx);
    }
    for (Object o : ctx.snap.statics()) {
      traceStrong(o, marked, ledger, ctx);
    }
    for (Object o : ctx.snap.rtsRoots()) {
      traceStrong(o, marked, ledger, ctx);
    }
    for (HsException e : ctx.snap.inboxExceptions()) {
      traceStrong(e, marked, ledger, ctx);
    }
    for (Object o : ctx.snap.nativeFrames()) {
      traceStrong(o, marked, ledger, ctx);
    }
    for (int i = 0; i < ctx.snap.fibers().size(); i++) {
      RootSnapshot.FiberRoots fr = ctx.snap.fibers().get(i);
      if (fr.park == RootSnapshot.ParkClass.STRONG
          || fr.park == RootSnapshot.ParkClass.ALWAYS_LIVE) {
        markFiber(ctx, i, marked, ledger);
      }
    }
    // In-flight inbox roots (ADR 0019 §2): targets/senders and S-6
    // ThreadId-kept fibers are live; handoff slots are strong roots even
    // outside the live prefix or when the target is not otherwise live.
    // DONE fibers still contribute nothing.
    for (int at : ctx.snap.inboxLiveFibers()) {
      markInboxFiber(ctx, at, marked, "inbox", ledger);
    }
    for (int at : ctx.snap.threadIdLiveFibers()) {
      markInboxFiber(ctx, at, marked, "threadId", ledger);
    }
    for (RootSnapshot.Handoff h : ctx.snap.handoffs()) {
      if (h.fiber < 0 || h.fiber >= ctx.snap.fibers().size()) {
        throw new UnsupportedRootException("handoff with an unknown fiber index");
      }
      Object[] lane = ctx.snap.fibers().get(h.fiber).rRegs;
      if (h.slot < 0 || h.slot >= lane.length) {
        throw new UnsupportedRootException("handoff slot outside the frozen lane");
      }
      traceStrong(lane[h.slot], marked, ledger, ctx);
    }
  }

  private static void markInboxFiber(
      TraceCtx ctx,
      int at,
      IdentityHashMap<Object, Boolean> marked,
      String what,
      Ledger ledger) {
    if (at < 0 || at >= ctx.fiberLive.length) {
      throw new UnsupportedRootException(what + " root with an unknown fiber index");
    }
    if (ctx.snap.fibers().get(at).state == FiberState.DONE) {
      return;
    }
    markFiber(ctx, at, marked, ledger);
  }

  /**
   * Trace one fiber's strong roots: the live register prefix, every live
   * stack slot, the resume copy, and the delivery exceptions. Wait resources,
   * tokens, and STM side queues are edge sources, never roots. A live
   * transaction or harness resume defeats stack accounting and aborts.
   * Execution-live implies semantically retained (D3).
   */
  private static void markFiber(
      TraceCtx ctx,
      int i,
      IdentityHashMap<Object, Boolean> marked,
      Ledger ledger) {
    RootSnapshot.FiberRoots fr = ctx.snap.fibers().get(i);
    if (ctx.fiberLive[i]) {
      return;
    }
    checkFiberTraceable(fr);
    ctx.fiberLive[i] = true;
    setRetained(ctx, i);
    for (int r = 0; r < fr.liveRefArgs && r < fr.rRegs.length; r++) {
      traceStrong(fr.rRegs[r], marked, ledger, ctx);
    }
    for (Object[] seg : fr.refSegments) {
      for (Object slot : seg) {
        traceStrong(slot, marked, ledger, ctx);
      }
    }
    if (fr.resume != null) {
      for (Object slot : fr.resume.refs) {
        traceStrong(slot, marked, ledger, ctx);
      }
    }
    traceStrong(fr.raised, marked, ledger, ctx);
    traceStrong(fr.deferredAsyncException, marked, ledger, ctx);
    for (HsException e : fr.pendingAsyncExceptions) {
      traceStrong(e, marked, ledger, ctx);
    }
    // Aliased label (L1): kept exactly when the fiber is marked.
    traceStrong(fr.label, marked, ledger, ctx);
  }

  /**
   * Phase-B contents trace. See Note [Blocked-fiber stacks stay roots for weak liveness].
   * The same frozen references {@link #markFiber} traces
   * (live register prefix, live stack slots, resume copy, delivery
   * exceptions; never the aliased label, a conditional edge source under
   * ADR 0023 H3 rather than stack contents), without marking the fiber
   * execution-live and
   * without touching the latched deadlock-oracle retention flags. Skips
   * fibers the phase-A fixed point already marked (their contents are in the
   * mark set) and never touches {@code DONE} fibers (callers exclude them).
   */
  private static void traceFiberContents(
      TraceCtx ctx,
      int i,
      IdentityHashMap<Object, Boolean> marked,
      Ledger ledger) {
    RootSnapshot.FiberRoots fr = ctx.snap.fibers().get(i);
    checkFiberTraceable(fr);
    for (int r = 0; r < fr.liveRefArgs && r < fr.rRegs.length; r++) {
      traceStrong(fr.rRegs[r], marked, ledger, ctx);
    }
    for (Object[] seg : fr.refSegments) {
      for (Object slot : seg) {
        traceStrong(slot, marked, ledger, ctx);
      }
    }
    if (fr.resume != null) {
      for (Object slot : fr.resume.refs) {
        traceStrong(slot, marked, ledger, ctx);
      }
    }
    traceStrong(fr.raised, marked, ledger, ctx);
    traceStrong(fr.deferredAsyncException, marked, ledger, ctx);
    for (HsException e : fr.pendingAsyncExceptions) {
      traceStrong(e, marked, ledger, ctx);
    }
    // Aliased label (L1) is never traced here: Phase-B content tracing is
    // not marking, and the label is a conditional edge source, never a
    // pass root (ADR 0023 H3). It survives only via a genuine slot above
    // (the same object staged as a stack/register ref), genuine Phase-A
    // marking in markFiber, or a reached DONE/retired holder edge.
  }

  /** Shared traceability gate: STM/harness state the pass cannot account. */
  private static void checkFiberTraceable(RootSnapshot.FiberRoots fr) {
    if (fr.currentTxn != null) {
      throw new UnsupportedRootException("live STM transaction log (U-STM-TXN)");
    }
    if (fr.stmResumeBody != null || fr.stmResumeTrace != null) {
      throw new UnsupportedRootException("harness STM resume state");
    }
  }

  /**
   * D2 iterative holder-edge expansion: the same frozen references {@link
   * #markFiber} traces, enqueued onto the pass's CURRENT work deque instead
   * of a fresh per-fiber trace. Holder chains of any length therefore stay
   * flat on one explicit worklist under the existing ledger guards; the
   * Java stack is never load-bearing (INV-STACK-001). The fiber is marked
   * once (fiberLive once-guard) and retained (D3).
   */
  private static void markFiberOnto(
      TraceCtx ctx,
      int i,
      ArrayDeque<Object> work,
      IdentityHashMap<Object, Boolean> marked,
      Ledger ledger) {
    RootSnapshot.FiberRoots fr = ctx.snap.fibers().get(i);
    if (ctx.fiberLive[i]) {
      return;
    }
    checkFiberTraceable(fr);
    ctx.fiberLive[i] = true;
    setRetained(ctx, i);
    for (int r = 0; r < fr.liveRefArgs && r < fr.rRegs.length; r++) {
      offer(work, fr.rRegs[r], marked, ledger);
    }
    for (Object[] seg : fr.refSegments) {
      for (Object slot : seg) {
        offer(work, slot, marked, ledger);
      }
    }
    if (fr.resume != null) {
      for (Object slot : fr.resume.refs) {
        offer(work, slot, marked, ledger);
      }
    }
    offer(work, fr.raised, marked, ledger);
    offer(work, fr.deferredAsyncException, marked, ledger);
    for (HsException e : fr.pendingAsyncExceptions) {
      offer(work, e, marked, ledger);
    }
    // Aliased label (L1): kept exactly when the fiber is marked outside
    // Phase B. Under the freezeRetention latch a holder reached solely via
    // Phase-B tracing (a transitive chain with no census root) still marks
    // contents above, but must not root its label solely via Phase B
    // (ADR 0023 H3: conditional edge source, never a pass root).
    if (!ctx.freezeRetention) {
      offer(work, fr.label, marked, ledger);
    }
  }

  /**
   * One round of key-conditioned weak activation (spike {@code A-09}): a
   * live weak whose canonical key is live has its value and finalizer traced.
   * Returns whether anything new was marked.
   */
  private static boolean activateWeaksAgainst(
      List<Weak> weaks, IdentityHashMap<Object, Boolean> marked, Ledger ledger, TraceCtx ctx) {
    boolean changed = false;
    for (Weak w : weaks) {
      if (w.stateAcquire() != Weak.LIVE) {
        continue;
      }
      // B3: the dead-key path keeps its single key take with zero new
      // allocation; only live keys take the bundled value/action view (one
      // monitor instead of three). The value is traced while the key is
      // live; a null action is skipped exactly as the old
      // hasAnyFinalizer/action pair skipped it.
      if (!isKeyLive(w.key(), marked, ledger, ctx)) {
        continue;
      }
      Object[] view = Weak.activationView(w);
      int before = marked.size();
      // Ephemeron edge: the value stays reachable while the key is, even
      // for no-finalizer weaks (deRefWeak# observes the value), so the
      // value is always traced here.
      traceStrong(view[1], marked, ledger, ctx);
      if (view[2] != null) {
        traceStrong(view[2], marked, ledger, ctx);
      }
      changed |= marked.size() > before;
    }
    return changed;
  }

  /**
   * Iterative identity trace over typed edges. {@code null}, the canonical
   * {@link Weak#DUMMY} sentinel, validated {@code Info}/{@code Code} leaves,
   * JDK value leaves, and exact no-ref shapes are leaves. Administrative
   * captures and anything without a typed rule abort. Required nulls abort
   * explicitly (M3); valid absent edges are skipped.
   */
  private static void traceStrong(
      Object start, IdentityHashMap<Object, Boolean> marked, Ledger ledger, TraceCtx ctx) {
    if (start == null) {
      return;
    }
    ledger.beforeRoot();
    ArrayDeque<Object> work = new ArrayDeque<>();
    offer(work, start, marked, ledger);
    while (!work.isEmpty()) {
      ledger.beforeDequeue();
      Object o = work.removeFirst();
      if (marked.containsKey(o)) {
        continue;
      }
      ledger.beforeMark(marked.size());
      marked.put(o, Boolean.TRUE);
      pushEdges(o, work, marked, ledger, ctx);
    }
  }

  /**
   * Guarded enqueue: the wall, edge, and queue budgets are checked
   * <em>before</em> the reference enters the queue, so no fanout is ever
   * enqueued ahead of its limit. {@code null} is a leaf and never enters;
   * an already-marked object accounts the edge but skips the queue (its own
   * edges were pushed when it was marked, so nothing is lost).
   */
  private static void offer(
      ArrayDeque<Object> work,
      Object o,
      IdentityHashMap<Object, Boolean> marked,
      Ledger ledger) {
    if (o == null) {
      return;
    }
    ledger.beforeEdge(work.size());
    if (marked.containsKey(o)) {
      return;
    }
    work.add(o);
  }

  /**
   * D1 exact holder resolution: the holder's fiber resolves by captured
   * identity through the snapshot's administrative owner list, and the
   * handle's frozen numeric id must match the captured fiber's id. A
   * holder for an uncaptured fiber, or a frozen id/identity mismatch,
   * aborts fail-closed. Numeric ids restart per scheduler and never
   * resolve retention on their own.
   */
  private static int resolveHolder(ThreadId t, TraceCtx ctx) {
    Integer at = ctx.fiberOwnerIndex.get(t.fiber);
    if (at == null) {
      throw new UnsupportedRootException(
          "ThreadId holder for uncaptured fiber id " + t.id);
    }
    if (ctx.snap.fibers().get(at).fiberId != t.id) {
      throw new UnsupportedRootException(
          "ThreadId holder id/fiber mismatch for captured fiber id " + t.id);
    }
    return at;
  }

  /**
   * H3 typed holder edge: a reached {@link ThreadId} keeps its captured
   * fiber's semantic state. A live fiber is marked (its label is traced as
   * part of its contents, enqueued onto the current work deque — D2, never
   * a fresh recursive trace); a retained DONE fiber contributes ONLY its
   * label (pinned Scav.c:137-138) — never stack, resume, exceptions, or
   * execution liveness ({@code fiberLive} is untouched for DONE,
   * preserving the S-6 conditional-fiber fixed point; only the D3
   * semantic-retention flag is set). No edge fires from the registry or
   * the memo: retention flows only from reached holders.
   */
  private static void traceHolderEdge(
      ThreadId t,
      TraceCtx ctx,
      ArrayDeque<Object> work,
      IdentityHashMap<Object, Boolean> marked,
      Ledger ledger) {
    // Frozen-snapshot rule, as in isKeyLive: consult the live `retired`
    // flag only when the snapshot does not name this exact generation
    // (captured-fiber identity plus frozen id; the snapshot carries no
    // lifetime). A holder the snapshot names traces its frozen contents
    // even if it has since retired live — the snapshot copies, never the
    // recycled shell. Only a genuine authentic-retired holder whose
    // snapshot names a replacement (or nothing) contributes ONLY its
    // frozen terminal label — never resolving to, marking, or retaining
    // the replacement generation. Every other uncaptured or mismatched
    // holder (including a forged duplicate with a hand-set retired flag)
    // falls through to resolveHolder and aborts fail-closed.
    Integer captured = ctx.fiberOwnerIndex.get(t.fiber);
    boolean snapshotNames =
        captured != null && ctx.snap.fibers().get(captured).fiberId == t.id;
    if (!snapshotNames && t.isAuthenticRetiredFor(t.fiber)) {
      offer(work, t.terminalLabel, marked, ledger);
      return;
    }
    int at = resolveHolder(t, ctx);
    RootSnapshot.FiberRoots fr = ctx.snap.fibers().get(at);
    if (fr.state == FiberState.DONE) {
      setRetained(ctx, at);
      offer(work, fr.label, marked, ledger);
      return;
    }
    markFiberOnto(ctx, at, work, marked, ledger);
  }

  private static void pushEdges(
      Object o,
      ArrayDeque<Object> work,
      IdentityHashMap<Object, Boolean> marked,
      Ledger ledger,
      TraceCtx ctx) {
    if (o == Weak.DUMMY) {
      return;
    }
    if (o instanceof Info info) {
      validateInfoLeaf(info, ledger);
      return;
    }
    if (o instanceof Code code) {
      validateCodeLeaf(code, ledger);
      return;
    }
    if (o instanceof String
        || o instanceof Boolean
        || o instanceof Byte
        || o instanceof Short
        || o instanceof Integer
        || o instanceof Long
        || o instanceof Float
        || o instanceof Double
        || o instanceof Character
        || o instanceof Class
        || o instanceof Enum) {
      return;
    }
    if (o instanceof Weak || o instanceof ByteArray || o instanceof NativeSegment) {
      return;
    }
    if (o instanceof HostRef) {
      // ADR 0032 §1.1 / INV-HEAP-002: a HostRef is a foreign payload,
      // never a Haskell-semantic root. The physical reference keeps
      // the target alive, but the semantic trace stops here and never
      // walks the arbitrary host object graph behind it, so Weak#
      // key reachability is unaffected by host topology.
      return;
    }
    if (o instanceof byte[]) {
      // W13-3 2-lane: a static-bytes owner sitting directly in f.r[]/f.rs[]
      // is a non-semantic static leaf (same rule as a STATIC Addr, which
      // stops without offering bytes). Never a root, never traversed.
      return;
    }
    if (o instanceof PromptTag) {
      return;
    }
    if (o instanceof ContinuationCapture cc) {
      cc.forEachSavedReference(ref -> {
        ledger.beforeScan();
        if (ref != null) {
          offer(work, ref, marked, ledger);
        }
      });
      return;
    }
    if (o instanceof ThreadId t) {
      // Typed holder edge (H3), ahead of the administrative-capture guard:
      // the holder's fiber reference resolves through the snapshot's
      // administrative owner index by identity (D1), never as a live object
      // edge (which the guard below must keep refusing); expansion stays
      // on this deque (D2), never a recursive trace.
      traceHolderEdge(t, ctx, work, marked, ledger);
      return;
    }
    if (o instanceof Fiber
        || o instanceof WaitEdge
        || o instanceof Message
        || o instanceof Capability
        || o instanceof Scheduler
        || o instanceof SparkPool
        || o instanceof SparkPool.Spark
        || o instanceof AsyncHarness
        || o instanceof TimerService
        || o instanceof TimerService.Handle
        || o instanceof NioWait
        || o instanceof NioWait.Registration
        || o instanceof BoundThread
        || o instanceof StableTable
        || o instanceof CafRegistry
        || o instanceof RtsLock
        || o instanceof Thread) {
      throw new UnsupportedRootException(
          "unclassified administrative capture " + o.getClass().getName());
    }
    if (o instanceof StableTable.StableName) {
      // HEAPADDR-PROFILE: the StableName carrier is a semantic leaf --
      // never an abort. A stable name must not retain its referent
      // (GHC stable-name semantics: only StablePtr roots retain; the
      // table's own entries are not roots), so no edge is offered even
      // though the carrier holds a referent field. Referent
      // reachability rides every other path; a directly rooted name
      // simply contributes nothing. Stop here; never traverse into
      // the referent.
      return;
    }
    if (o instanceof Addr.Anchor) {
      // HEAPADDR-PROFILE: the managed anchor is administrative and
      // NON-semantic. It is physically strong (keeps the original
      // valid) but contributes no Haskell reachability edge: an
      // address-only-referenced original still reads semantically
      // dead. Stop here; never traverse into the referent. (Anchors
      // are reachable only via Addr.owner, and the Addr branch below
      // never offers them; this guard pins the stop explicitly.)
      return;
    }
    if (o instanceof Addr a) {
      if (a.profile() == Addr.Profile.NATIVE && a.owner instanceof NativeSegment seg) {
        offer(work, seg, marked, ledger);
      }
      // MANAGED/PURE/STATIC stop here by construction: only NATIVE
      // segments traverse. ConN still offers the Addr object itself
      // (lifetime carrier); the anchor behind a managed Addr is never
      // offered, so no semantic edge is added.
      return;
    }
    if (o instanceof CompactRegion region) {
      // COMPACT-SEAM (Goal 0028): the region carrier is a classified
      // lifetime node, never an abort. A directly rooted Compact# retains
      // its attached graph storage (when attached; a bare region simply
      // has no members). The attach routing is weak-keyed and fires only
      // from a reached carrier, so it is never a global root.
      ledger.beforeScan();
      CompactGraphStorage storage = CompactGraphStorage.forRegion(region);
      if (storage != null) {
        offer(work, storage, marked, ledger);
      }
      return;
    }
    if (o instanceof CompactGraphStorage storage) {
      // COMPACT-SEAM (Goal 0028): storage keeps the region carrier plus
      // every member. The carrier re-offer is already marked on the
      // member path (billed, then skipped); every member offer extends
      // retention to the whole region, so one reachable member retains
      // all its siblings. The snapshot is taken under the storage
      // monitor and offered outside it; enumeration is scan-billed.
      offer(work, storage.region(), marked, ledger);
      for (Con member : compactMembers(storage, ledger)) {
        offer(work, member, marked, ledger);
      }
      return;
    }
    if (o instanceof Con con) {
      // COMPACT-SEAM (Goal 0028): the copy-written Con -> region
      // semantic edge. A member keeps its owning carrier; the carrier
      // keeps the storage and the storage keeps every member (above).
      // Null for non-members: no edge, no behavior change off the seam.
      // Payload edges still dispatch by shape below, untouched.
      Object compactOwner = con.compactOwner();
      if (compactOwner != null) {
        offer(work, compactOwner, marked, ledger);
      }
    }
    if (o instanceof Con.C0
        || o instanceof Con.W1
        || o instanceof Con.W2
        || o instanceof Con.W3
        || o instanceof Con.W4) {
      return;
    }
    if (o instanceof Con.R1 c) {
      Object r0 = c.ref0();
      if (r0 == null) {
        throw new UnsupportedRootException("Con.R1 with a null reference field");
      }
      offer(work, r0, marked, ledger);
      return;
    }
    if (o instanceof Con.R2 c) {
      Object r0 = c.ref0();
      Object r1 = c.ref1();
      if (r0 == null || r1 == null) {
        throw new UnsupportedRootException("Con.R2 with a null reference field");
      }
      offer(work, r0, marked, ledger);
      offer(work, r1, marked, ledger);
      return;
    }
    if (o instanceof Con.TmcR2 c) {
      Object r0 = c.ref0();
      Object r1 = c.ref1();
      if (r0 == null || r1 == null) {
        throw new UnsupportedRootException("Con.TmcR2 with a null reference field");
      }
      offer(work, r0, marked, ledger);
      offer(work, r1, marked, ledger);
      return;
    }
    if (o instanceof Con.W1R1 c) {
      Object r0 = c.ref0();
      if (r0 == null) {
        throw new UnsupportedRootException("Con.W1R1 with a null reference field");
      }
      offer(work, r0, marked, ledger);
      return;
    }
    if (o instanceof Con.R3 c) {
      Object r0 = c.ref(0);
      Object r1 = c.ref(1);
      Object r2 = c.ref(2);
      if (r0 == null || r1 == null || r2 == null) {
        throw new UnsupportedRootException("Con.R3 with a null reference field");
      }
      offer(work, r0, marked, ledger);
      offer(work, r1, marked, ledger);
      offer(work, r2, marked, ledger);
      return;
    }
    if (o instanceof Con.R4 c) {
      Object r0 = c.ref(0);
      Object r1 = c.ref(1);
      Object r2 = c.ref(2);
      Object r3 = c.ref(3);
      if (r0 == null || r1 == null || r2 == null || r3 == null) {
        throw new UnsupportedRootException("Con.R4 with a null reference field");
      }
      offer(work, r0, marked, ledger);
      offer(work, r1, marked, ledger);
      offer(work, r2, marked, ledger);
      offer(work, r3, marked, ledger);
      return;
    }
    if (o instanceof Con.W1R2 c) {
      Object r0 = c.ref(0);
      Object r1 = c.ref(1);
      if (r0 == null || r1 == null) {
        throw new UnsupportedRootException("Con.W1R2 with a null reference field");
      }
      offer(work, r0, marked, ledger);
      offer(work, r1, marked, ledger);
      return;
    }
    if (o instanceof Con.W2R1 c) {
      Object r0 = c.ref(0);
      if (r0 == null) {
        throw new UnsupportedRootException("Con.W2R1 with a null reference field");
      }
      offer(work, r0, marked, ledger);
      return;
    }
    if (o instanceof Con.W2R2 c) {
      Object r0 = c.ref(0);
      Object r1 = c.ref(1);
      if (r0 == null || r1 == null) {
        throw new UnsupportedRootException("Con.W2R2 with a null reference field");
      }
      offer(work, r0, marked, ledger);
      offer(work, r1, marked, ledger);
      return;
    }
    if (o instanceof Con.W2R3 c) {
      Object r0 = c.ref(0);
      Object r1 = c.ref(1);
      Object r2 = c.ref(2);
      if (r0 == null || r1 == null || r2 == null) {
        throw new UnsupportedRootException("Con.W2R3 with a null reference field");
      }
      offer(work, r0, marked, ledger);
      offer(work, r1, marked, ledger);
      offer(work, r2, marked, ledger);
      return;
    }
    if (o instanceof Con.W1R3 c) {
      Object r0 = c.ref(0);
      Object r1 = c.ref(1);
      Object r2 = c.ref(2);
      if (r0 == null || r1 == null || r2 == null) {
        throw new UnsupportedRootException("Con.W1R3 with a null reference field");
      }
      offer(work, r0, marked, ledger);
      offer(work, r1, marked, ledger);
      offer(work, r2, marked, ledger);
      return;
    }
    if (o instanceof Con.W1R4 c) {
      Object r0 = c.ref(0);
      Object r1 = c.ref(1);
      Object r2 = c.ref(2);
      Object r3 = c.ref(3);
      if (r0 == null || r1 == null || r2 == null || r3 == null) {
        throw new UnsupportedRootException("Con.W1R4 with a null reference field");
      }
      offer(work, r0, marked, ledger);
      offer(work, r1, marked, ledger);
      offer(work, r2, marked, ledger);
      offer(work, r3, marked, ledger);
      return;
    }
    if (o instanceof Con.W3R1 c) {
      Object r0 = c.ref0();
      if (r0 == null) {
        throw new UnsupportedRootException("Con.W3R1 with a null reference field");
      }
      offer(work, r0, marked, ledger);
      return;
    }
    if (o instanceof Con.R5 c) {
      Object r0 = c.ref(0);
      Object r1 = c.ref(1);
      Object r2 = c.ref(2);
      Object r3 = c.ref(3);
      Object r4 = c.ref(4);
      if (r0 == null || r1 == null || r2 == null || r3 == null || r4 == null) {
        throw new UnsupportedRootException("Con.R5 with a null reference field");
      }
      offer(work, r0, marked, ledger);
      offer(work, r1, marked, ledger);
      offer(work, r2, marked, ledger);
      offer(work, r3, marked, ledger);
      offer(work, r4, marked, ledger);
      return;
    }
    if (o instanceof Con.R6 c) {
      Object r0 = c.ref(0);
      Object r1 = c.ref(1);
      Object r2 = c.ref(2);
      Object r3 = c.ref(3);
      Object r4 = c.ref(4);
      Object r5 = c.ref(5);
      if (r0 == null || r1 == null || r2 == null || r3 == null || r4 == null || r5 == null) {
        throw new UnsupportedRootException("Con.R6 with a null reference field");
      }
      offer(work, r0, marked, ledger);
      offer(work, r1, marked, ledger);
      offer(work, r2, marked, ledger);
      offer(work, r3, marked, ledger);
      offer(work, r4, marked, ledger);
      offer(work, r5, marked, ledger);
      return;
    }
    if (o instanceof Con.R7 c) {
      Object r0 = c.ref(0);
      Object r1 = c.ref(1);
      Object r2 = c.ref(2);
      Object r3 = c.ref(3);
      Object r4 = c.ref(4);
      Object r5 = c.ref(5);
      Object r6 = c.ref(6);
      if (r0 == null || r1 == null || r2 == null || r3 == null || r4 == null || r5 == null
          || r6 == null) {
        throw new UnsupportedRootException("Con.R7 with a null reference field");
      }
      offer(work, r0, marked, ledger);
      offer(work, r1, marked, ledger);
      offer(work, r2, marked, ledger);
      offer(work, r3, marked, ledger);
      offer(work, r4, marked, ledger);
      offer(work, r5, marked, ledger);
      offer(work, r6, marked, ledger);
      return;
    }
    if (o instanceof Con.R8 c) {
      Object r0 = c.ref(0);
      Object r1 = c.ref(1);
      Object r2 = c.ref(2);
      Object r3 = c.ref(3);
      Object r4 = c.ref(4);
      Object r5 = c.ref(5);
      Object r6 = c.ref(6);
      Object r7 = c.ref(7);
      if (r0 == null || r1 == null || r2 == null || r3 == null || r4 == null || r5 == null
          || r6 == null || r7 == null) {
        throw new UnsupportedRootException("Con.R8 with a null reference field");
      }
      offer(work, r0, marked, ledger);
      offer(work, r1, marked, ledger);
      offer(work, r2, marked, ledger);
      offer(work, r3, marked, ledger);
      offer(work, r4, marked, ledger);
      offer(work, r5, marked, ledger);
      offer(work, r6, marked, ledger);
      offer(work, r7, marked, ledger);
      return;
    }
    if (o instanceof Con.ConN c) {
      pushConN(c, work, marked, ledger);
      return;
    }
    if (o instanceof Con wc && Con.isWideCompanion(wc)) {
      // Iso-05 part 2: module-private wide companions trace through the Con
      // virtuals (Loader-verified final J/Object fields plus safe accessor
      // overrides). A null captured reference aborts, like every other
      // constructor shape.
      for (int i = 0, n = wc.refCount(); i < n; i++) {
        ledger.beforeScan();
        Object ref = wc.ref(i);
        if (ref == null) {
          throw new UnsupportedRootException("wide Con with a null reference field");
        }
        offer(work, ref, marked, ledger);
      }
      return;
    }
    if (o instanceof Con) {
      throw new UnsupportedRootException("constructor of unknown shape");
    }
    if (o instanceof Pap p) {
      // W11-0 seam: read through accessors. R4-scan: every slot costs a scan
      // unit (like HsArray/FrameSnap above), so a null-filled PAP aborts
      // instead of walking unbilled; the offer then charges the edge.
      for (int i = 0, n = p.refCount(); i < n; i++) {
        ledger.beforeScan();
        Object ref = p.refAt(i);
        if (ref == null) {
          throw new UnsupportedRootException("Pap with a null captured reference");
        }
        offer(work, ref, marked, ledger);
      }
      return;
    }
    if (o instanceof Thunk t) {
      // Wave 22C (ISO-03b): no per-object selector shortening during the
      // trace. Shortening is strictly in-place at allocation/enter time
      // (settled target with a settled field publishes; otherwise the
      // parent is retained until publish), so tracing stays conservative
      // and never mutates heap state (INV-HEAP-002 release still happens
      // at publish, which clears the target slot).
      if (t.stateAcquire() == Thunk.INDIRECTION) {
        Object payload = t.payload();
        if (payload == null) {
          throw new UnsupportedRootException("INDIRECTION thunk with a null payload");
        }
        // D-100: no CAF/Pap carve-out: a settled CAF whose value is a Pap
        // must be traced strongly like any other INDIRECTION payload, or a
        // weak keyed only through that Pap is wrongly selected as dead.
        offer(work, payload, marked, ledger);
        return;
      }
      if (!ctx.allowRuntimeClosures) {
        throw new UnsupportedRootException("unevaluated or blackholed thunk (U-THUNK-ENV)");
      }
      for (int i = 0, n = t.refCount(); i < n; i++) {
        ledger.beforeScan();
        Object ref = t.refAt(i);
        if (ref != null) {
          offer(work, ref, marked, ledger);
        }
      }
      // See Note [Blackhole owner alone cannot retain a conditional fiber]:
      // the owner edge is administrative maintenance, never a phase-A seed
      // for a CONDITIONAL fiber. STRONG/ALWAYS_LIVE owners keep the edge
      // (independently rooted in traceRoots regardless); wait edges,
      // inbox/ThreadId roots, and phase-B stack tracing still retain or
      // trace a CONDITIONAL fiber through their own paths.
      if (t.blackholeOwner() != null && ctx.fiberOwnerIndex != null) {
        Integer ownerIdx = ctx.fiberOwnerIndex.get(t.blackholeOwner());
        if (ownerIdx != null
            && ctx.snap.fibers().get(ownerIdx).state != FiberState.DONE
            && ctx.snap.fibers().get(ownerIdx).park != RootSnapshot.ParkClass.CONDITIONAL) {
          markFiberOnto(ctx, ownerIdx, work, marked, ledger);
        }
      }
      return;
    }
    if (o instanceof Thunk.RaiseClosure rc) {
      HsException ex = rc.exception();
      if (ex == null) {
        throw new UnsupportedRootException("raise closure with a null exception");
      }
      offer(work, ex, marked, ledger);
      return;
    }
    if (o instanceof MutVar mv) {
      Object v = mv.read();
      if (v != null) {
        offer(work, v, marked, ledger);
      }
      return;
    }
    if (o instanceof HsArray ha) {
      int n = ha.length();
      for (int i = 0; i < n; i++) {
        // R4-scan: every slot costs, so a null-filled array aborts instead of
        // walking unbilled.
        ledger.beforeScan();
        Object e = ha.read(i);
        if (e != null) {
          offer(work, e, marked, ledger);
        }
      }
      return;
    }
    if (o instanceof TVar tv) {
      Object v = tv.readRaw();
      if (v != null) {
        offer(work, v, marked, ledger);
      }
      return;
    }
    if (o instanceof MVar mv) {
      pushMVar(mv, work, marked, ledger);
      return;
    }
    if (o instanceof ApStack.FrameSnap snap) {
      for (Object ref : snap.refs) {
        // R4-scan: every slot costs, so null-filled frames abort instead of
        // walking unbilled.
        ledger.beforeScan();
        if (ref != null) {
          offer(work, ref, marked, ledger);
        }
      }
      return;
    }
    if (o instanceof ApStack ap) {
      if (!ctx.allowRuntimeClosures) {
        throw new UnsupportedRootException("suspended ApStack without a frame accessor (U-APSTACK)");
      }
      for (ApStack.FrameSnap frame : ap.frames()) {
        ledger.beforeScan();
        if (frame != null) {
          offer(work, frame, marked, ledger);
        }
      }
      return;
    }
    if (o instanceof HsException e) {
      Object p = e.payload();
      if (p == null) {
        if (HsException.STM_RETRY.equals(e.tag())) {
          return;
        }
        throw new UnsupportedRootException(
            "HsException(" + e.tag() + ") with a null payload");
      }
      offer(work, p, marked, ledger);
      return;
    }
    if (o instanceof StableTable.StablePtr sp) {
      if (sp.referent == null) {
        throw new UnsupportedRootException("StablePtr with a null referent");
      }
      offer(work, sp.referent, marked, ledger);
      return;
    }
    throw new UnsupportedRootException("unclassified value " + o.getClass().getName());
  }

  /**
   * H6-field: {@code Info} is final with an exact known shape. Only {@code
   * code} can capture (nullable for constructors); the name is a {@code
   * String} leaf, the rest are primitives or a {@code byte[]} leaf. A
   * capturing code aborts before deaths.
   */
  private static void validateInfoLeaf(Info info, Ledger ledger) {
    if (info.code != null) {
      validateCodeLeaf(info.code, ledger);
    }
  }

  /**
   * H6-field: fail closed on unclassified captures in a {@code Code} leaf. A
   * subclass instance that holds a live guest reference would silently drop
   * that edge as a bare leaf; instead, any non-null reference field that is
   * not a safe leaf value aborts before deaths. Primitive and static fields
   * carry no edge. Unreadable fields abort (fail closed). R3-R3: the exact
   * known generated-module metadata tables are administration (see {@link
   * #isGeneratedModule} and {@link #isGeneratedMetadataField}); every other
   * capture, including extra fields on a generated-shaped class, still aborts.
   * R4-scan: every reflected field and every Object[] capture element costs a
   * scan unit, so unbounded shapes abort instead of walking unbilled.
   */
  private static void validateCodeLeaf(Code c, Ledger ledger) {
    Class<?> klass = c.getClass();
    if (klass == MallocOps.AdjustorTerminalCode.class) {
      validateAdjustorTerminalCodeLeaf(c, ledger);
      return;
    }
    boolean generated = isGeneratedModule(klass, ledger);
    while (klass != null && klass != Object.class) {
      for (java.lang.reflect.Field field : REFLECTED_FIELDS.get(klass)) {
        ledger.beforeScan();
        if (java.lang.reflect.Modifier.isStatic(field.getModifiers())) {
          continue;
        }
        if (field.getType().isPrimitive()) {
          continue;
        }
        if (generated && isGeneratedMetadataField(field)) {
          continue;
        }
        Object v;
        try {
          field.setAccessible(true);
          v = field.get(c);
        } catch (RuntimeException | IllegalAccessException e) {
          throw new UnsupportedRootException("unreadable Code capture "
              + klass.getName() + "." + field.getName());
        }
        if (v == null || isSafeLeafValue(v)) {
          continue;
        }
        if (generated
            && field.getType() == Info[].class
            && field.getName().equals("papDescriptors")
            && v instanceof Info[] papDescs) {
          for (Info d : papDescs) {
            ledger.beforeScan();
            if (d != null && !d.isCodeFreePapDescriptor()) {
              throw new UnsupportedRootException("unclassified Code capture "
                  + klass.getName() + "." + field.getName()
                  + " (" + d.getClass().getName() + " kind=" + d.kind + ")");
            }
          }
          continue;
        }
        if (v instanceof Object[] arr) {
          boolean captured = false;
          for (Object e : arr) {
            ledger.beforeScan();
            if (e != null && !isSafeLeafValue(e)) {
              captured = true;
              break;
            }
          }
          if (!captured) {
            continue;
          }
        }
        throw new UnsupportedRootException("unclassified Code capture "
            + klass.getName() + "." + field.getName()
            + " (" + v.getClass().getName() + ")");
      }
      klass = klass.getSuperclass();
    }
  }

  /**
   * Exact closed classification for the per-terminal handler code (exact
   * class only; a same-shaped impostor stays on the generic fail-closed
   * path). The instance shape must be exactly the fourteen known fields by
   * name and type: any addition, removal, rename, or retype aborts before
   * deaths. Guest captures ({@code retainedOuter}, {@code pendingFailure},
   * {@code pendingMessageCon}, {@code pendingHeadCons},
   * {@code pendingRenderFallback}) are read for shape but NEVER offered
   * from this {@code Code} leaf: MallocOps duplicates every one onto live
   * stack slots below the retained frame during every terminal ENTER (the
   * slots may alias), and only those slots confer retention, so a
   * field-only root still dies. {@code self}/{@code messageReturn} are
   * exempt only when they are this code's own descriptors ({@code
   * info.code == c}); generic {@code Info} values are never safe leaves.
   * {@code pendingMessageSeen} is an administrative identity index (its
   * elements are never offered) and {@code pendingMessage} is a plain
   * {@code StringBuilder} buffer. {@code tag} is a {@code String} leaf and
   * the boolean phase flags are primitives. Superclass {@code Code} fields
   * must stay primitive-only. Every reflected field is scan-billed.
   */
  private static void validateAdjustorTerminalCodeLeaf(Code c, Ledger ledger) {
    Class<?> klass = MallocOps.AdjustorTerminalCode.class;
    java.util.HashSet<String> seen = new java.util.HashSet<>();
    for (java.lang.reflect.Field field : REFLECTED_FIELDS.get(klass)) {
      ledger.beforeScan();
      String name = field.getName();
      Class<?> type = field.getType();
      if (java.lang.reflect.Modifier.isStatic(field.getModifiers())) {
        if (!type.isPrimitive()) {
          throw new UnsupportedRootException(
              "unclassified Code capture " + klass.getName() + "." + name + " (static)");
        }
        continue;
      }
      Class<?> expected = adjustorTerminalFieldType(name);
      if (expected == null || expected != type) {
        throw new UnsupportedRootException(
            "unclassified Code capture " + klass.getName() + "." + name);
      }
      seen.add(name);
      if (type.isPrimitive()) {
        continue;
      }
      Object v;
      try {
        v = field.get(c);
      } catch (RuntimeException | IllegalAccessException e) {
        throw new UnsupportedRootException(
            "unreadable Code capture " + klass.getName() + "." + name);
      }
      switch (name) {
        case "tag" -> {
          if (v != null && !isSafeLeafValue(v)) {
            throw unclassifiedTerminalCapture(klass, name, v);
          }
        }
        case "self", "messageReturn" -> {
          if (!(v instanceof Info info) || info.code != c) {
            throw unclassifiedTerminalCapture(klass, name, v);
          }
        }
        case "pendingMessage" -> {
          if (v != null && !(v instanceof StringBuilder)) {
            throw unclassifiedTerminalCapture(klass, name, v);
          }
        }
        case "pendingMessageSeen" -> {
          if (v != null && !(v instanceof java.util.Set)) {
            throw unclassifiedTerminalCapture(klass, name, v);
          }
        }
        case "pendingFailure", "retainedOuter", "pendingRenderFallback",
            "pendingMessageCon", "pendingHeadCons" -> {
          // Guest capture: retention rides live stack slots only.
        }
        default -> throw unclassifiedTerminalCapture(klass, name, v);
      }
    }
    if (seen.size() != 15) {
      throw new UnsupportedRootException(
          "unclassified Code capture " + klass.getName() + " (incomplete terminal shape)");
    }
    Class<?> sup = klass.getSuperclass();
    while (sup != null && sup != Object.class) {
      for (java.lang.reflect.Field field : REFLECTED_FIELDS.get(sup)) {
        ledger.beforeScan();
        if (field.getType().isPrimitive()) {
          continue;
        }
        throw new UnsupportedRootException(
            "unclassified Code capture " + sup.getName() + "." + field.getName());
      }
      sup = sup.getSuperclass();
    }
  }

  private static UnsupportedRootException unclassifiedTerminalCapture(
      Class<?> klass, String name, Object v) {
    return new UnsupportedRootException(
        "unclassified Code capture "
            + klass.getName()
            + "."
            + name
            + " ("
            + (v == null ? "null" : v.getClass().getName())
            + ")");
  }

  /** The exact closed instance shape of {@code AdjustorTerminalCode}. */
  private static Class<?> adjustorTerminalFieldType(String name) {
    return switch (name) {
      case "tag" -> String.class;
      case "self", "messageReturn" -> Info.class;
      case "fallback", "pendingRenderMode", "pendingSettlingRooted", "renderDisabled",
          "failedWhileReporting" ->
          boolean.class;
      case "pendingFailure", "retainedOuter", "pendingRenderFallback", "pendingMessageCon" ->
          Object.class;
      case "pendingMessage" -> StringBuilder.class;
      case "pendingMessageSeen" -> java.util.Set.class;
      case "pendingHeadCons" -> Con.class;
      default -> null;
    };
  }

  /**
   * R3-R3: whether {@code klass} carries the exact known generated-module
   * field quartet the backend emits for every module class (private final
   * instance tables {@code infos}/{@code imports}/{@code statics}/{@code
   * cons}; the linker instantiates them through {@code (Info[], Object[],
   * Info[])}). All four names <em>and</em> types must be present; a partial
   * same-name shape stays fail-closed. The exemption covers only the four
   * tables: any further instance field on the class is still validated.
   * R4-scan: every reflected field costs a scan unit.
   */
  private static boolean isGeneratedModule(Class<?> klass, Ledger ledger) {
    boolean infos = false;
    boolean imports = false;
    boolean statics = false;
    boolean cons = false;
    while (klass != null && klass != Object.class) {
      for (java.lang.reflect.Field field : REFLECTED_FIELDS.get(klass)) {
        ledger.beforeScan();
        if (java.lang.reflect.Modifier.isStatic(field.getModifiers())) {
          continue;
        }
        if (field.getType().isPrimitive()) {
          continue;
        }
        String name = field.getName();
        Class<?> type = field.getType();
        infos |= name.equals("infos") && type == Info[].class;
        imports |= name.equals("imports") && type == Info[].class;
        statics |= name.equals("statics") && type == Object[].class;
        cons |= name.equals("cons") && type == Info[].class;
      }
      klass = klass.getSuperclass();
    }
    return infos && imports && statics && cons;
  }

  /**
   * R3-R3: one exact known generated metadata table. The {@code Info[]} tables
   * ({@code infos}, {@code imports}, {@code cons}) hold module/import/ctor
   * descriptors only (administration; hoisted Wave 10-4
   * {@code papDescriptors} is NOT exempted blindly here and instead validates
   * each slot via {@link Info#isCodeFreePapDescriptor()} under
   * {@link Ledger#beforeScan()}). Hoisted {@code papRepTemplates}
   * ({@code byte[][]}) holds immutable primitive layout vectors only (no
   * reference elements by array type). The {@code statics} table holds real
   * guest roots, but they are rooted separately through the snapshot's statics
   * list, so this edge confers no liveness here: a value reachable only
   * through a module's statics table is still collected.
   */
  private static boolean isGeneratedMetadataField(java.lang.reflect.Field field) {
    String name = field.getName();
    Class<?> type = field.getType();
    if (type == Info[].class) {
      return name.equals("infos") || name.equals("imports") || name.equals("cons");
    }
    if (type == byte[][].class) {
      return name.equals("papRepTemplates");
    }
    return type == Object[].class && (name.equals("statics") || name.equals("clabels"));
  }

  /** JDK value leaves and primitive arrays: no guest edge by construction. */
  private static boolean isSafeLeafValue(Object v) {
    if (v instanceof String
        || v instanceof Boolean
        || v instanceof Byte
        || v instanceof Short
        || v instanceof Integer
        || v instanceof Long
        || v instanceof Float
        || v instanceof Double
        || v instanceof Character
        || v instanceof Class
        || v instanceof Enum) {
      return true;
    }
    Class<?> vc = v.getClass();
    return vc.isArray() && vc.getComponentType().isPrimitive();
  }

  /**
   * COMPACT-SEAM (Goal 0028) member snapshot: the region members of one
   * reached storage, copied under the storage monitor and offered by the
   * caller outside it. The member map is storage-private and this slice
   * owns no storage edit, so the read is reflective and fail-closed: any
   * lookup or access failure aborts the pass with zero deaths instead of
   * silently dropping retention. Every enumerated slot is scan-billed
   * (R4-scan precedent); each member offer is edge-billed by {@link
   * #offer}.
   */
  private static List<Con> compactMembers(CompactGraphStorage storage, Ledger ledger) {
    IdentityHashMap<Con, Boolean> members;
    try {
      java.lang.reflect.Field field = CompactGraphStorage.class.getDeclaredField("members");
      field.setAccessible(true);
      @SuppressWarnings("unchecked")
      IdentityHashMap<Con, Boolean> map = (IdentityHashMap<Con, Boolean>) field.get(storage);
      members = map;
    } catch (RuntimeException | ReflectiveOperationException e) {
      throw new UnsupportedRootException(
          "unreadable compact member map (" + e.getClass().getSimpleName() + ")");
    }
    if (members == null) {
      throw new UnsupportedRootException("compact member map missing");
    }
    ArrayList<Con> snapshot;
    synchronized (storage) {
      snapshot = new ArrayList<>(members.size());
      for (Con member : members.keySet()) {
        ledger.beforeScan();
        snapshot.add(member);
      }
    }
    return snapshot;
  }

  /**
   * {@code ConN} references in field order: the descriptor's representation
   * vector decides how many reference slots exist. A descriptor that
   * disagrees with storage aborts rather than reading out of bounds. A null
   * in a required reference slot aborts explicitly (M3).
   *
   * <p>Metadata leaves: additive {@code Info} semantic tags (when present)
   * are size-accounting metadata only and are NEVER consulted here. In
   * particular the carrier refs below are never filtered with {@code
   * fieldIsClosure}: every non-word lane stays a lifetime edge (an {@code
   * Addr} payload keeps its edge even though it is not a closure).
   */
  private static void pushConN(
      Con.ConN c, ArrayDeque<Object> work, IdentityHashMap<Object, Boolean> marked, Ledger ledger) {
    int refs = 0;
    int fields = c.info.fieldCount();
    for (int i = 0; i < fields; i++) {
      if (!Abi.isWord(c.info.fieldRep(i))) {
        refs++;
      }
    }
    try {
      for (int i = 0; i < refs; i++) {
        Object ref = c.ref(i);
        if (ref == null) {
          throw new UnsupportedRootException("ConN with a null reference field " + i);
        }
        offer(work, ref, marked, ledger);
      }
    } catch (IndexOutOfBoundsException e) {
      throw new UnsupportedRootException("ConN descriptor disagrees with storage");
    }
  }

  /**
   * The full value through the non-consuming {@link MVar#peekTrace} read:
   * no scratch fiber and no harness trace append (D-104). Empty
   * contributes nothing. A full MVar holding a null value is a valid
   * absent edge and is skipped (M3).
   */
  private static void pushMVar(
      MVar mv, ArrayDeque<Object> work, IdentityHashMap<Object, Boolean> marked, Ledger ledger) {
    Object val = mv.peekTrace();
    if (val != null) {
      offer(work, val, marked, ledger);
    }
  }
}
