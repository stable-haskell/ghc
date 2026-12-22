// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.MethodHandles;
import java.lang.invoke.VarHandle;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Collections;
import java.util.IdentityHashMap;
import java.util.List;
import java.util.Map;

/**
 * Deterministic capability scheduler (Goal 0009 / W1.2 ownership core).
 *
 * <p>Implements {@link Waker}: every cross-fiber wake is {@link #postToOwner},
 * applied by the owning capability only. {@link RtsLock#LOCK} guards inbox
 * append, run-queue mutation, and shared wait-queue mutation (O2-2 / Decision
 * 3). {@link #step} / {@link #stepCapability} drain only the capability about
 * to run (O2-10). {@link Fiber#park} is the sole {@link Abi#BLOCK} entry for
 * migrated producers; see {@link OwnershipResiduals} for named leftovers.
 *
 * <p><b>Ownership table (Addition A / O2T-D2):</b> at most <em>one carrier
 * thread per capability at a time</em>. Binding is per capability <em>loop</em>,
 * not per step: {@link #bindCarrier} when the carrier starts running a
 * capability, {@link #unbindCarrier(int)} when it stops; between steps the
 * binding stays. {@link #ready} with {@code owner == null} refuses (a fiber is
 * readied only by a bound owner or through the inbox). Wakes are applied only
 * by that owner at named drain points: (1) after a BLOCK return completes; (2)
 * before the next dispatch; (3) at DONE. A second carrier per capability is a
 * CAS hard fault (O2T-D1).
 *
 * <p>Not Loom. Not one Java thread per fiber. Java interruption is not delivery.
 */
public final class Scheduler implements Waker {
  /**
   * Shared scheduler trace (Decision 3): one synchronized list so two carriers
   * cannot corrupt or lose entries. All Scheduler appends also hold
   * {@link RtsLock#LOCK}; resource classes may append via the synchronized list.
   */
  // w263b-02: the fast runtime is committed permanently, so the trace is
  // always the discarding list (the former fast-mode production shape);
  // no property lookup remains on the construction or dispatch paths.
  public final List<String> trace =
      new java.util.AbstractList<String>() {
        @Override
        public boolean add(String s) {
          return false;
        }

        @Override
        public String get(int index) {
          throw new IndexOutOfBoundsException();
        }

        @Override
        public int size() {
          return 0;
        }
      };

  /**
   * True exactly when {@link #trace} retains entries. Guards per-step
   * string formatting on the dispatch fast path: in production the trace
   * is a discarding list, so building {@code "run " + id} strings would
   * allocate on every dispatch for nothing.
   */
  // w263b-02: committed fast runtime — the trace never retains entries.
  private final boolean recordTrace = false;

  /**
   * Wave 29I: package-private read of {@link #recordTrace} for event
   * services (e.g. {@link StartupEvents}) that must run silent over
   * {@link StmTxn#NO_TRACE} in production instead of appending to the
   * discarding scheduler trace on every arm/fire.
   */
  boolean recordsTrace() {
    return recordTrace;
  }

  /**
   * Wave 29P: sender label for async-request diagnostics. The label is only
   * observed through {@link AsyncHarness#events} / {@link AsyncReq#toString},
   * both discarded under {@code FAST_RUNTIME}; when tracing is off pass a
   * constant so disabled tracing allocates no {@code "fiber" + id} string.
   */
  private String throwToSource(Fiber sender) {
    return recordTrace ? "fiber" + sender.id : "fiber";
  }

  /**
   * Wave 29I: true when deferred migrations are pending. Caller holds
   * {@link RtsLock#LOCK} (the map is guarded by it).
   */
  boolean hasPendingMigrationsLocked() {
    return pendingMigrationCount != 0;
  }

  public final List<Capability> caps = new ArrayList<>();
  final SignalIngressService signalIngress = new SignalIngressService(this);

  /**
   * W35B v2 (Gate-2) / w263b-02: the fast regime is committed permanently
   * (the startup property that used to be sampled once here is retired),
   * so every gate reading this field folds to true and the MVar wake hot
   * path ({@code postWake} → {@link #postHandoffWake} per hand-off) pays
   * one final-field load and zero property lookups. The user-facing FFI
   * contract ({@link #isAllowUserFfi}) is untouched: it still decides FFI
   * permission live, never a fast-path gate.
   */
  private final boolean fastRuntimeAtInit;

  /**
   * Wave B3 / w263b-02: direct-handoff slot arming (See Note [B3 Direct
   * Handoff Slot]). Formerly the construction-pinned raw fast-mode
   * property; the gate is now committed (always armed, like production
   * always ran with it armed). Final: the hot hand-off pays one field
   * read, never a property lookup.
   */
  private final boolean handoffSlotArmed;

  /**
   * Wave 29BD: structural single-capability flag, exactly {@code caps.size()
   * == 1} for the life of this scheduler (capabilities are built once in
   * the constructor and never added or removed afterwards). Hot gates read
   * this final field instead of the {@code List.size()} virtual call. It is
   * structural only: the speculative {@link
   * RtsSwitchPoints#isSingleCapability} guard is still checked separately
   * wherever speculation matters.
   */
  private final boolean singleCap;

  // Wave 29H: the D-014 per-capability ADMINISTRATIVE in-dispatch marker now
  // lives directly on Capability.dispatchingFiber (same record, same
  // RtsLock.LOCK guard, zero Integer boxing and zero hashing per dispatch).
  // All helpers below keep their exact contracts.

  /**
   * D-015 deferred migration requests: per-fiber FIFO of destination
   * capabilities, in acceptance order. Every accepted {@link #migrate} call
   * appends exactly one request — ordered, never coalesced, no numerical
   * cap, no eviction. Guarded by {@link RtsLock#LOCK}. Emptied queues are
   * removed. Administrative record only (like the D-014 marker): carries no
   * Haskell state and is excluded from semantic-root enumeration (the
   * snapshot taker reads the registry, inboxes, and throwTo requests only).
   */
  private final IdentityHashMap<Fiber, ArrayDeque<Integer>> pendingMigrations =
      new IdentityHashMap<>();

  /**
   * Wave 29S: O(1) mirror of {@link #pendingMigrations}{@code .size()}.
   * Mutated only under {@link RtsLock#LOCK}, on every put/remove of the map,
   * so {@code pendingMigrationCount == pendingMigrations.size()} always holds.
   * Read by {@link #hasPendingMigrationsLocked} and the fast dispatch entry
   * with zero {@code IdentityHashMap} dereference.
   */
  private int pendingMigrationCount;

  /**
   * Note [B3 Direct Handoff Slot]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * A single-fiber direct-handoff slot for the single-capability
   * wake/switch shape (a fiber parks while its peer is woken on the same
   * capability with nobody else queued). When {@link
   * #postHandoffWakeLocked} takes the zero-allocation bypass and the
   * run queue is empty with no fiber already stashed, the woken fiber
   * is stashed here instead of {@code runq.addLast}; the next dequeue
   * ({@link #takeNext}, {@link #tryBeginFastDispatch}, {@link
   * #tryChainNextLocked}) takes it without any {@code ArrayDeque}
   * push/pop. Guarded by {@link RtsLock#LOCK} like the run queue, set
   * only on single-capability schedulers (the fill gate requires {@code
   * singleCap}), so multi-capability behavior is untouched.
   *
   * <p>w263b-02: the fused regime is committed permanently (the fill
   * gate {@link #handoffSlotArmed} and the batch-chain gate {@link
   * #fastRuntimeAtInit} are both always armed, exactly as production
   * ran with the retired startup property armed). Every leg that
   * inspects run-queue occupancy already observes the slot (See Note
   * [B3 Handoff Visibility]), so wake/switch hops skip the push/pop
   * round-trip unconditionally. The gates read final fields, so the hot
   * hand-off pays no extra probe (no benchmark, symbol, or workload
   * names anywhere on this path, INV-QUAL-006).
   *
   * <p>Fairness (INV-RTS-001/002): the slot fills only when the run
   * queue is empty, the stashed fiber is consumed before the run queue
   * everywhere, and any fiber enqueued while the slot is occupied lands
   * behind it — the slot fiber is logically enqueued first, so strict
   * FIFO order is preserved and no sibling can starve (the slot fiber
   * is always the next dispatch). The choke points ({@link
   * #enqueueLocked}, {@link #dequeueLocked}) treat slot membership as
   * queue membership, so the fiber can never double-queue or strand,
   * and every slow-path, idle, deadlock-scan, migration, and shutdown
   * leg observes it (See Note [B3 Handoff Visibility]).
   *
   * <p>Note [B3 Handoff Visibility]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Every leg that inspects run-queue occupancy must observe the slot:
   * {@link #takeNext} (slow-path dequeue), the fast-path dequeue gates
   * in {@link #tryBeginFastDispatch} / {@link #tryChainNextLocked}, the
   * {@link #stepBoundaryBatch} / {@link #stepCapability} empty checks
   * (so a stashed fiber never pays a spurious ingress poll), the idle
   * occupancy probe, and {@link #shutdown} (which nulls it after all
   * fibers are DONE). A stashed fiber that turns out faulted or
   * STM-armed at consume time parks at the run-queue head and the
   * caller falls back to the exact slow path. Zero benchmark, symbol,
   * or workload names on this path (INV-QUAL-006).
   */
  private Fiber directHandoff;

  /*
   * Note [B3 Wake-Restore Budget]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The hand-off wake ({@link #postHandoffWakeLocked}, 269 B pre-slice)
   * and the fused dispatch entries ({@link #tryBeginFastDispatch} 211 B,
   * {@link #tryChainNextLocked} 231 B pre-slice) run on every wake
   * hand-off, so their cold arms stay outlined: the defensive ThrowToBlocker /
   * Fiber unlink re-check on the wake bypass (the gate proved an MVar
   * blocker, for which it is a proven no-op) and the refused-candidate
   * restores (requeue head, flag heal, activity close) on both dispatch
   * entries. Every outline is a pure code motion: same lock (callers hold
   * RtsLock.LOCK), same order, same queue position and flag value, same
   * trace lines, same wake attribution (INV-RTS-001..004, INV-RTS-004 JMM
   * ordering, INV-STACK-001..005). The chained restore additionally heals
   * {@code runQueueCap} for a refused stashed fiber (which arrives
   * off-queue with the flag cleared): without the heal a later
   * {@code enqueueLocked} would double-queue it. Zero new flags, zero
   * workload identity anywhere on these paths (INV-QUAL-006).
   */

  /**
   * Record the dispatching fiber. Returns false when the capability
   * already has a live dispatch record — a nested entry must be
   * refused BEFORE entering the dispatch call and its finally
   * cleanup, or the inner cleanup would destroy the outer marker.
   */
  private boolean markDispatchBegin(Capability c, Fiber f) {
    synchronized (RtsLock.LOCK) {
      if (c.dispatchingFiber != null || boundaryPermitBlocksLocked()) {
        return false;
      }
      c.dispatchingFiber = f;
      return true;
    }
  }

  /**
   * Clear the dispatch record, but ONLY the marker this invocation
   * owns: a stale or foreign record is left untouched.
   */
  private void markDispatchEnd(Capability c, Fiber f) {
    synchronized (RtsLock.LOCK) {
      if (c.dispatchingFiber == f) {
        c.dispatchingFiber = null;
        // A freed dispatch marker may admit a waiting bound carrier
        // (bound dispatch takes the same per-capability marker); signal
        // registered bound tasks only -- empty map on the common path.
        signalBoundCarriersLocked();
      }
    }
  }

  /**
   * Signal the bound carrier of {@code f} (if it has a registered bound
   * task) that it may now be runnable. Caller holds {@link RtsLock#LOCK}
   * (lock order RtsLock -&gt; task monitor, the frozen order). Enqueue and
   * direct-handoff sites funnel here so a bound fiber woken by its
   * capability owner (wake, throwTo delivery, STM retry-wake) promptly
   * readmits its own carrier -- and no other carrier ever takes it.
   */
  private void signalBoundCarrierLocked(Fiber f) {
    BoundTask task = boundTasks.get(f);
    if (task != null) {
      task.signalCarrier();
    }
  }

  /**
   * Signal every registered bound carrier. Caller holds {@link RtsLock#LOCK}.
   * Package-visible for the {@code hs_try_putmvar} enqueue, which queues
   * owner-deferred work on a capability whose bound carrier may be parked
   * in {@code awaitCarrierSignal} and must be woken to drain it.
   */
  void signalBoundCarriersLocked() {
    if (!boundTasks.isEmpty()) {
      for (BoundTask task : boundTasks.values()) {
        task.signalCarrier();
      }
    }
  }

  /** True when the fiber is the recorded dispatch on any capability. */
  private boolean isDispatchingFiber(Fiber f) {
    synchronized (RtsLock.LOCK) {
      for (Capability c : caps) {
        if (c.dispatchingFiber == f) {
          return true;
        }
      }
      return false;
    }
  }

  /** True when the capability already has a live dispatch record. */
  private boolean isDispatchOccupied(Capability c) {
    synchronized (RtsLock.LOCK) {
      return c.dispatchingFiber != null;
    }
  }

  /**
   * True when the calling carrier thread already has a live dispatch on
   * any capability it holds. A nested scheduler entry on that thread is
   * an unsupported recursive carrier run (it could unbind the outer
   * capability); the entry points refuse it without touching queues or
   * bindings.
   */
  private boolean carrierDispatchesOnAnyCap(Thread self) {
    synchronized (RtsLock.LOCK) {
      // Wave 29P: indexed loop (zero Iterator allocation); single-cap
      // schedulers avoid loop overhead entirely.
      if (singleCap) {
        Capability only = caps.get(0);
        return only.carrier == self && only.dispatchingFiber != null;
      }
      for (int i = 0, n = caps.size(); i < n; i++) {
        Capability c = caps.get(i);
        if (c.carrier == self && c.dispatchingFiber != null) {
          return true;
        }
      }
      return false;
    }
  }

  /**
   * Scheduler-owned program-name metadata for the belch/report legs (the
   * default-hook {@code "prog: "} prefix). Set once by {@link Main} at
   * startup from the program jar basename; never a mutable global, never
   * reset. Null or empty omits the prefix (direct-constructed schedulers
   * in checks). Volatile: set-before-start publication plus explicit
   * cross-thread reads from report legs on any carrier.
   */
  public volatile String programName;

  /**
   * Captured program argv (Goal 0028 packaging): set once by {@link Main}
   * at startup from the launcher argv (argv0 = program artifact path),
   * retained through flush, finalizers, and teardown, never closed
   * mid-run. Null when uncaptured (direct-constructed schedulers in
   * checks, the unpackaged CLI path). Volatile: set-before-start
   * publication plus cross-thread reads from FFI fill legs.
   */
  public volatile ProgramArgv programArgv;

  /**
   * Process-owned exit request ({@link RuntimeExitControl}): published by
   * the requesting fiber's exit leg, replacing any earlier request
   * (overtake, never first-wins). Observable even when a child fiber
   * requests exit. Read by the driver loops (prompt termination) and the
   * shutdown phases (overtake checks). Volatile: set-before-observe
   * publication across carriers.
   */
  public volatile RuntimeExitControl.Request exitRequest;
  /**
   * Cap-0 harness alias for single-capability callers. Multi-cap delivery uses
   * {@link #harnessOf(Fiber)} / {@link Capability#async} (DN-3 / TD-2).
   */
  public final AsyncHarness async;
  public final SparkPool sparks;
  /**
   * All fibers ever spawned (shutdown outcomes; O2-6): live fibers plus
   * retained-DONE fibers plus DONE fibers no collection has yet classified.
   * The registry is never pruned here: even a DONE fiber whose last
   * published collection left it unretained stays captured (its holder may
   * be resurrected later through a dying weak's finalizer closure, which
   * resolves through the snapshot's administrative owner index). O(eligible)
   * census scans read {@link #censusEligible}, never this list.
   */
  private final List<Fiber> registry = new ArrayList<>();
  /**
   * Census-eligible fibers in spawn order (W5-3): every fiber registered in
   * {@link #registry} while eligible. A DONE fiber whose last published
   * collection left it unretained is dropped here (kept in {@link
   * #registry}); a later collection that retains it re-adds it. Guarded by
   * {@link RtsLock#LOCK}. Read by {@link #censusEligibleSnapshot} so
   * repeated {@code listThreads} scans stay proportional to
   * live/retained threads, never to completed history.
   */
  private final ArrayList<Fiber> censusEligible = new ArrayList<>();
  /**
   * Wave 34K demand-driven ADR-0019 semantic reclamation for {@code listThreads}
   * workloads (thread-enumerate): counts registered fibers that transitioned to
   * {@link FiberState#DONE} since the last published semantic collection, and
   * records whether any {@code listThreads} census read ever happened. When the
   * backlog reaches {@link #DONE_CENSUS_THRESHOLD} on a single-cap scheduler
   * that has served {@code listThreads}, the DONE transition (or the next
   * census read) arms one {@link Weak#requestPass} so the next BLOCK/YIELD
   * boundary runs a real {@link ThreadCensus} collection and drops unreachable
   * DONE fibers from {@link #censusEligible} (never dropped directly, never via
   * {@code System.gc} or {@code WeakReference}). Guarded by {@link RtsLock#LOCK}.
   */
  static final int DONE_CENSUS_THRESHOLD = 32;
  // w289-e04: volatile so the lock-free census hits below can observe the
  // Wave-34K arm condition without RtsLock.LOCK; writes stay under the
  // lock at the existing sites (spawn/DONE publication, census reads).
  private volatile boolean listThreadsObserved = false;
  private volatile int unclassifiedDoneSinceCensus = 0;
  /**
   * W21-3 epoch-cached census snapshot (thread-enumerate fast path):
   * incremented on every fiber spawn and fiber termination (DONE
   * publication), so repeated {@code listThreads#} calls with unchanged
   * membership reuse the cached snapshot array instead of rebuilding an
   * {@code ArrayList} + {@code forFiber} scan. The cache is cleared
   * immediately on termination, so a terminated fiber is NEVER retained in
   * a stale snapshot (INV-HEAP-002 non-semantic root discipline: the cache
   * is administrative, never a GC pass root, and the snapshot taker reads
   * the registry/censusEligible, never this cache). Guarded by {@link
   * RtsLock#LOCK}.
   */
  // w289-e04: volatile epoch + cache fields publish the per-epoch cache
  // to lock-free readers (see censusEligibleSnapshot); every write stays
  // under RtsLock.LOCK at the existing bump/build sites, and readers
  // confirm the epoch before and after reading the cache (seqlock read).
  private volatile long threadCensusEpoch = 0L;
  private volatile Fiber[] cachedCensusFibers = null;
  private volatile List<Fiber> cachedCensusView = null;
  private volatile long cachedCensusEpoch = -1L;
  /**
   * W29B epoch-cached {@code ThreadId} holder snapshot ({@code
   * listThreads#} fast path): built from the same {@link #censusEligible}
   * membership as {@link #censusEligibleSnapshot} on first use per epoch,
   * so repeated {@code listThreads#} calls clone one cached {@code
   * ThreadId[]} instead of rebuilding an {@code ArrayList}, refilling an
   * {@code HsArray}, and re-resolving every holder. Cleared on the exact
   * same {@link #bumpThreadCensusLocked} epoch bump as {@link
   * #cachedCensusFibers} (spawn, termination, census publication), so a
   * terminated or collection-dropped fiber is NEVER retained in a stale
   * holder array: zero semantic retention of collected DONE fibers beyond
   * the live epoch (same INV-HEAP-002 administrative discipline: the
   * snapshot taker reads the registry/{@code censusEligible}, never this
   * cache). Holder identity is canonical ({@link ThreadId#forFiber}, the
   * H4 sole creation site), so a cloned array observes the same holders
   * as the per-call resolution. Guarded by {@link RtsLock#LOCK}.
   */
  private volatile Object[] cachedTidSnapshot = null;
  /**
   * Program that owns this scheduler's run (Goal 0024 weak family).
   * Attached once by {@code Main} after link; the snapshot taker reads
   * its statics. Volatile for safe publication before fibers run; a
   * second attach with a different program is a hard fault.
   */
  private volatile Linker programLinker;
  /**
   * Per-root raw dispatch status (Goal 0024 D1). Identity-keyed (==, never
   * equals); each root enters with {@link Abi#CONTINUE} at publication.
   * Guarded by {@link RtsLock#LOCK}. Non-root fibers are never recorded.
   */
  private final Map<Fiber, Integer> rootStatus = new IdentityHashMap<>();
  /**
   * The startup main task (Goal 0028 Hello slice). Installed once by {@code
   * Main} when the startup root is created OS-bound; boundSAFE adapters
   * resolve the main task here instead of inventing one. Guarded by {@link
   * RtsLock#LOCK}. Null until the startup path installs it; shutdown
   * detach stays open (no detach API yet).
   */
  private BoundTask mainTask;

  /**
   * forkOS bound tasks by their bound fiber (identity-keyed). Registered
   * under {@link RtsLock#LOCK} at scheduler-atomic bound-fork publication
   * ({@code ThreadOps.forkOS_createThread}) and at {@link #installMainTask};
   * removed at carrier exit / rollback. The dequeue paths
   * ({@link #takeNext}, {@link #tryBeginFastDispatch},
   * {@link #tryChainNextLocked}) consult it so a bound fiber is never
   * dispatched on a carrier other than its attached task carrier, and an
   * unbound fiber is never dispatched on a bound carrier (INV-RTS-001).
   * Guarded by {@link RtsLock#LOCK}. Administrative only: never a GC pass
   * root beyond the fibers the run queues/registry already retain
   * (INV-HEAP-002).
   */
  private final Map<Fiber, BoundTask> boundTasks = new IdentityHashMap<>();

  /**
   * Note [Safe adjustor child settlement]: a safe {@code dynamic} call
   * (see {@code MallocOps#requestAdjustor}) runs its callback as a child
   * fiber on the caller's own scheduler instead of a safe-io worker, so
   * nesting recurses in heap scheduler space with constant Java depth.
   * {@link #adjustorSettles} maps a live child to its settle-once record
   * (guarded by {@link RtsLock#LOCK}); {@link #publishDoneLocked}
   * captures and settles the record in that same lock section
   * ({@code AdjustorSettle#settleLocked}): a W1/fault outcome posts
   * the existing safe-io completion to the caller's inbox (every
   * driver drains the inbox before its empty-queue verdict, so no
   * path can strand it), a raised payload forks a terminal fiber
   * that publishes the ordered exit request as scheduled work.
   * Exactly once: the map removal at capture is the single winner,
   * racing shutdown's {@link #detachAdjustorLocked} under the same
   * lock.
   */
  private final Map<Fiber, MallocOps.AdjustorSettle> adjustorSettles = new IdentityHashMap<>();

  /**
   * Total budget for the shutdown bound-carrier quiescence phase
   * ({@link #quiesceBoundCarriers(long)}): one deadline for every pass
   * and carrier, never a per-carrier budget that sums. Parked or
   * dispatching carriers observe {@link #stopped} at their next loop
   * top and exit in milliseconds; only a carrier wedged in a native
   * call can consume the whole budget, and it is never force-stopped.
   */
  static final long BOUND_CARRIER_QUIESCE_BUDGET_NANOS = 2_000_000_000L;

  /**
   * Outcome of the most recent {@link #quiesceBoundCarriers(long)}:
   * true only when it completed with no live non-self bound carrier
   * and the caller was not itself mid-dispatch (a self-dispatch
   * refusal records false even though the live list, which excludes
   * the caller, is then empty). Read by {@code Main} to gate the
   * global C-finalizer drain (no census or global finalizers until
   * live bound carriers quiesce). Volatile: written by whichever
   * thread ran shutdown quiescence.
   */
  private volatile boolean shutdownBoundQuiesced;

  /** Names of the live non-self bound carriers at the last quiescence refusal. */
  private volatile List<String> shutdownLiveBoundCarriers = List.of();

  /**
   * Single-capability boundary-pass permit (boundlock70): holder-thread
   * identity for the permit spanning one stopped-world snapshot through
   * its publish. Guarded by {@link RtsLock#LOCK}; null when no pass is
   * live. Acquired atomically with the owner and no-live-dispatch-marker
   * check (below), so no check-then-release window exists: while held,
   * every dispatch-marker acquisition by another thread (bound take /
   * pending delivery / owner dispatch entry) refuses, so a bound carrier
   * cannot start mutating dispatch during the census snapshot, whose
   * per-fiber capture runs lock-free. The holder thread itself may still
   * dispatch (finalizer drain reentrancy); a nested permit attempt by
   * the holder refuses and preserves the owed pass. Multi-capability
   * schedulers never acquire it (refused at acquisition, preserving the
   * multi-cap handshake protocol). Release signals bound carriers, whose
   * generation-sampled wait then retries admission (no lost wake).
   */
  private Thread boundaryPermitHolder;

  /**
   * M1 listThreads census (NON-SEMANTIC, INV-HEAP-002): per-fiber DONE
   * eligibility overrides from the last published semantic collection.
   * Identity-keyed (==, never equals); absent means eligible. Guarded by
   * {@link RtsLock#LOCK}. Never a pass root: {@link ThreadCensus} publishes
   * here, {@link ThreadObserveOps} reads through {@link
   * #censusEligibleSnapshot}, and the registry itself is never pruned.
   */
  private final Map<Fiber, Boolean> censusEligibility = new IdentityHashMap<>();
  /**
   * M1 census epoch generation. Every {@link #censusOpenEpoch} supersedes
   * earlier un-published epochs; only the latest generation can publish via
   * {@link #censusPublish}. Guarded by {@link RtsLock#LOCK}.
   */
  private long censusEpoch;
  /**
   * M1 hook: weak-death delivery records (see {@link #drainWeakDeaths}).
   * The pass claims deaths and runs their C finalizers synchronously;
   * each death's Haskell action is delivered by a spawned finalizer
   * fiber ({@link #spawnFinalizerFibers}), never by retaining the
   * death records here: the records are not accumulated once the
   * fibers are spawned, so repeated {@code performGC} calls cannot
   * grow this list or retain dead key/value/action references.
   * Guarded by {@link RtsLock#LOCK}. Drain via {@link #drainWeakDeaths}.
   */
  private final ArrayList<WeakTrace.Death> pendingWeakDeaths = new ArrayList<>();
  /**
   * w275-s3b: spawned Haskell-finalizer fibers awaiting synchronous drain
   * at GC safe points (see {@link WeakFamily}). Administrative only
   * (INV-HEAP-002): never a semantic root, never consulted by the pass
   * snapshot. Registration happens under {@link RtsLock#LOCK} in
   * {@link #spawnFinalizerFibers}; the drain poll takes the family
   * monitor alone and steps fibers with no lock held.
   */
  private final WeakFamily weakFamily = new WeakFamily();
  /** Optional timer completion ingress (interface map §2 / M1). */
  private TimerService timers;
  /**
   * Wave 29AZ armed-timeout set for {@code System.Timeout.timeout}
   * (zero watchdog {@code forkIO} / {@code killThread#} on the fast path).
   * Eager (never null): the ingress guards probe its volatile minimum, so an
   * empty queue costs one volatile read and no clock, lock, or allocation.
   */
  private final TimeoutOps.Queue timeoutQueue;
  /** Optional NIO completion ingress (interface map §2 / M1). */
  private NioWait nio;
  private int rr;
  private boolean stopped;
  /**
   * W4-6: lock-free thread-id allocation. The field stays a primitive per-
   * scheduler {@code int} (the ThreadId seam reads it reflectively as an int
   * and the frozen seam requires duplicate numeric ids across schedulers);
   * allocation steps it with a {@link VarHandle} {@code getAndAdd} so
   * concurrent spawns on one scheduler never share an id. Ids are still
   * published atomically with registry/queue insertion under {@link
   * RtsLock#LOCK} at each spawn site; only the counter step itself avoids
   * the global lock.
   */
  private volatile int nextId = 1;

  /** Lock-free stepper for the per-scheduler {@link #nextId} counter. */
  private static final VarHandle NEXT_ID_VH;

  static {
    try {
      NEXT_ID_VH =
          MethodHandles.lookup().findVarHandle(Scheduler.class, "nextId", int.class);
    } catch (ReflectiveOperationException e) {
      throw new ExceptionInInitializerError(e);
    }
  }
  /**
   * D-049: the scheduler's configured stack limit. Set from every
   * {@link #newRoot} (the root's limit, from {@code --stack-limit} or
   * {@link Abi#DEFAULT_STACK_LIMIT}); {@link #spawnFinalizerFibers} uses
   * this root limit, while {@link #forkConfigured} copies the parent's
   * limit, so no fork or finalizer invents its own cap.
   */
  private volatile int configuredStackLimit = Abi.DEFAULT_STACK_LIMIT;
  /**
   * Embedded allocation-limit grace (300 KiB): the counter reset on
   * each allocation-limit trip for schedulers constructed through the
   * legacy constructor and for detached fibers with no owning
   * scheduler. The packaged {@code JarMain} lane instead supplies the
   * pinned native default (100 KiB) or the explicit block-rounded
   * {@code +RTS -xq<size>} grace through the configured constructor.
   */
  static final long EMBEDDED_ALLOC_LIMIT_GRACE = 300L * 1024L;

  /**
   * This scheduler's immutable allocation-limit grace in bytes: the
   * counter value reset on each allocation-limit trip (pinned
   * {@code rts/Schedule.c} {@code TSO_ALLOC_LIMIT} arm). Set once at
   * construction; the dispatcher reads it through the tripping
   * fiber's owning scheduler and never re-reads launch configuration.
   */
  final long allocLimitGrace;
  /**
   * D-075/D-076: last main-root stack limit, shared across scheduler
   * instances (upcall schedulers are per-carrier-thread instances that never
   * see Main's --stack-limit otherwise). Updated in {@link #newRoot} for
   * main roots; new schedulers initialize from it.
   */
  private static volatile int lastRootStackLimit = Abi.DEFAULT_STACK_LIMIT;
  /** D-088: retained fibers from the last census pass (skip in idle deadlock scan). */
  private volatile java.util.Set<Fiber> lastCensusRetained = java.util.Set.of();
  /** Decision 5: stale-token wakes refused (counted; test asserts). */
  int staleWakeRefused;
  /**
   * Fused cadence ingresses served (See Note [Fused Cadence Ingress];
   * counted; test asserts). Incremented once per 64-tick boundary that the
   * batch entry handles inline instead of round-tripping through the slow
   * step. Plain field: only the owning carrier touches it on the batch path.
   */
  int fusedCadenceIngress;
  /**
   * Driver-visible process exit status (R-7 / USAGE.md). Starts at
   * {@link Abi#EXIT_OK}; a carrier-loop {@link Exception} from
   * {@link Dispatcher#run} records {@link Abi#EXIT_FAULT} (exit 4). {@link Error}
   * is not caught — OOM/InternalError must propagate (MF-6).
   */
  private volatile int exitStatus = Abi.EXIT_OK;
  /**
   * Prepared {@link AsyncReq} for a posted {@link MessageThrowTo} (Slice B).
   * Survives sender re-park so owner apply can honour revoke without a second
   * allocate (R-3 reuses senders across many posts).
   */
  // Two posts can have identical record components across a cancellation,
  // including the exact exception object. Each owns a separate revoke bit
  // and generation proof. Never identify a post by record equality. The
  // map monitor is a leaf lock. Do not enter RTS code while holding it.
  private final Map<MessageThrowTo, AsyncReq> throwToRequests =
      Collections.synchronizedMap(new IdentityHashMap<>());

  /**
   * O(1) active-{@code throwTo}-wait index (Perf Wave 8, WT 8-1), owned by
   * this scheduler and guarded by {@link RtsLock#LOCK}. Package-visible so
   * {@link ThrowToBlocker} links/unlinks in its own critical sections and
   * checks can observe emptiness; every mutation still takes the lock.
   */
  final ThrowToWaitIndex throwToWaitIndex = new ThrowToWaitIndex();

  /**
   * Last {@code ghcjvm.allowUserFfi} property observed, with its parsed
   * value, published as ONE immutable snapshot in ONE volatile. A torn pair
   * is impossible: readers either see the previous {@code (raw, enabled)}
   * pair or the next one, never a {@code raw} from one toggle with an {@code
   * enabled} from another. Re-reads are reference-compared ({@code ==})
   * first, so the steady-state fast path skips re-parsing while mid-JVM
   * {@code System.setProperty} toggles (a new reference, or an equal value
   * under a new reference) are honoured on the very next call — identical
   * semantics to {@link Boolean#getBoolean}, with zero locking.
   */
  private record AllowUserFfiSnap(String raw, boolean enabled) {}

  private static volatile AllowUserFfiSnap allowUserFfiCache = freshAllowUserFfiSnap();

  private static AllowUserFfiSnap freshAllowUserFfiSnap() {
    String raw = System.getProperty("ghcjvm.allowUserFfi");
    return new AllowUserFfiSnap(raw, "true".equalsIgnoreCase(raw));
  }

  static boolean isAllowUserFfi() {
    String cur = System.getProperty("ghcjvm.allowUserFfi");
    AllowUserFfiSnap snap = allowUserFfiCache;
    String raw = snap.raw();
    if (cur != raw && (cur == null || !cur.equals(raw))) {
      snap = new AllowUserFfiSnap(cur, "true".equalsIgnoreCase(cur));
      allowUserFfiCache = snap;
    }
    return snap.enabled();
  }

  // w263b-02: the fastRuntimeSnap snapshot cache is deleted with the flag.

  /**
   * Note [Scheduler Fast-Runtime Single Probe]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * w263b-02: the fast regime is committed permanently. This predicate
   * was the single live probe every hot dispatch-turn path sampled
   * through {@code fastRuntimeAtInit || isFastRuntime()}; it now folds
   * to {@code true} with zero property lookups on any path (the former
   * snapshot cache and its per-call {@code System.getProperty} re-read
   * are deleted). It gates only tracing, storage-release, and
   * wake-routing fast paths — never {@code throwTo} delivery, masking,
   * interruptibility, or TSO waking (INV-STACK-001..005,
   * INV-RTS-001..004). Zero benchmark, symbol, or workload names appear
   * on any of these paths (INV-QUAL-006).
   *
   * <p>Pure-performance fast path (Perf Wave 9-6 Part A), committed:
   * the discarding trace, {@code recordTrace == false}, and fast
   * {@link #ackThrowers} paths are always on, exactly as the packaged
   * runtime ran with the retired startup property armed. Never a
   * permission check: Loader/FFI verification still reads {@link
   * #isAllowUserFfi} alone.
   */
  static boolean isFastRuntime() {
    return true;
  }

  /**
   * Drop the wait-index edge for a wait that just ended. {@code blocker} is
   * the wait resource the sender was parked on (a {@link ThrowToBlocker} or
   * a legacy direct target pin); non-throwTo resources are ignored. Unlinks
   * ONLY this registration's edge — a stale cancel never disturbs a newer
   * registration for the same {@code (target, sender)} pair — through the
   * blocker's owning scheduler, which is where the edge was linked; the
   * local index is also unlinked defensively so a cross-scheduler park
   * recorded on this scheduler never retains a dead sender either.
   * Idempotent. Caller holds {@link RtsLock#LOCK}.
   */
  void unlinkThrowToWaiter(Object blocker, Fiber sender) {
    if (blocker instanceof ThrowToBlocker tb) {
      Scheduler owner = tb.owner() != null ? tb.owner() : this;
      owner.throwToWaitIndex.unlink(tb.target(), sender, tb);
      if (owner != this) {
        throwToWaitIndex.unlink(tb.target(), sender, tb);
      }
    } else if (blocker instanceof Fiber t) {
      throwToWaitIndex.unlink(t, sender, t);
      Scheduler targetSched = t.scheduler;
      if (targetSched != null && targetSched != this) {
        targetSched.throwToWaitIndex.unlink(t, sender, t);
      }
    } else {
      return;
    }
    // Defensive: a wait that ends here must leave no edge for this sender in
    // a previous foreign index either (a re-parked replacement prunes there
    // at park time; this closes any orphaned registration the park did not
    // see). No-op when the sender has no other registration.
    if (sender != null && sender.lastThrowToWaitIndex != null) {
      sender.lastThrowToWaitIndex.removeSender(sender);
      sender.lastThrowToWaitIndex = null;
    }
  }

  /**
   * Cross-scheduler replacement re-park prune (Wave 8-1 P2). Before
   * {@code sender} registers a new wait on {@code newIndex} (or leaves its
   * wait set entirely with {@code newIndex == null}), drop every stale edge
   * for {@code sender} in its previous foreign index
   * ({@link Fiber#lastThrowToWaitIndex}) as well as {@code newIndex}, and
   * unlink the prior {@code sender.blockedOn} ({@link ThrowToBlocker} or
   * legacy direct {@link Fiber} pin) through every scheduler that may hold
   * it. Idempotent. Caller holds {@link RtsLock#LOCK}.
   */
  static void pruneReplacedThrowToWait(Fiber sender, Object newBlocker, ThrowToWaitIndex newIndex) {
    if (sender == null) {
      return;
    }
    ThrowToWaitIndex last = sender.lastThrowToWaitIndex;
    if (last != null && last != newIndex) {
      last.removeSender(sender);
    }
    Object old = sender.blockedOn;
    if (old == null || old == newBlocker) {
      return;
    }
    if (old instanceof ThrowToBlocker tb) {
      Scheduler owner = tb.owner();
      ThrowToWaitIndex ownerIdx = owner != null ? owner.throwToWaitIndex : null;
      if (ownerIdx != null) {
        ownerIdx.unlink(tb.target(), sender, tb);
      }
      Scheduler home = sender.scheduler;
      ThrowToWaitIndex homeIdx = home != null ? home.throwToWaitIndex : null;
      if (homeIdx != null && homeIdx != ownerIdx) {
        homeIdx.unlink(tb.target(), sender, tb);
      }
      if (newIndex != null && newIndex != ownerIdx && newIndex != homeIdx) {
        newIndex.unlink(tb.target(), sender, tb);
      }
    } else if (old instanceof Fiber t) {
      Scheduler home = sender.scheduler;
      if (home != null) {
        home.throwToWaitIndex.unlink(t, sender, t);
      }
      Scheduler targetSched = t.scheduler;
      if (targetSched != null && targetSched != home) {
        targetSched.throwToWaitIndex.unlink(t, sender, t);
      }
      if (newIndex != null) {
        newIndex.unlink(t, sender, t);
      }
      if (last != null) {
        last.unlink(t, sender, t);
      }
    }
  }

  /**
   * Cold stale-pin refusal for {@link #linkDirectThrowToWait} (B3): the
   * string-concat diagnostic lives out of line. Same text.
   */
  private static IllegalStateException faultDirectPin(Fiber target, Fiber sender) {
    return new IllegalStateException(
        "linkDirectThrowToWait without a live direct pin for target=" + target.id
            + " sender=" + sender.id);
  }

  /**
   * Index a legacy direct {@code sender.blockedOn == target} pin, so the
   * death drain sees it exactly like a {@link ThrowToBlocker} wait. The
   * sender must already be parked on the target ({@code blockedOn} is the
   * target, state is {@link FiberState#BLOCKED}); the matching end-of-wait
   * unlink runs in {@link #unlinkThrowToWaiter}. Idempotent for a live pin.
   * Caller holds {@link RtsLock#LOCK}.
   */
  void linkDirectThrowToWait(Fiber target, Fiber sender) {
    if (target == null || sender == null) {
      throw new NullPointerException("linkDirectThrowToWait");
    }
    if (sender.blockedOn != target) {
      throw faultDirectPin(target, sender);
    }
    // Cross-scheduler replacement re-park (Wave 8-1 P2): the direct pin was
    // already published in blockedOn above, so the previous foreign edge is
    // only reachable through the sender's last index — prune it as well as
    // this index before linking, and record this index as the last one.
    pruneReplacedThrowToWait(sender, target, throwToWaitIndex);
    throwToWaitIndex.link(target, sender, target);
    sender.lastThrowToWaitIndex = throwToWaitIndex;
  }

  /**
   * GC-trace accessors (Goal 0024 weak family). The snapshot taker
   * enumerates every registered fiber (DONE fibers contribute nothing
   * but stay captured for inbox-target resolution), the in-flight
   * throwTo requests, and the attached program's statics. Registry and
   * inbox copies take {@link RtsLock#LOCK}; the throwTo map is weakly
   * consistent. Valid only with the world stopped at a GC safe point
   * (single-cap owner at the BLOCK boundary first).
   */
  public void attachProgram(Linker linker) {
    if (linker == null) {
      throw new IllegalArgumentException("program linker");
    }
    Linker prev = programLinker;
    if (prev != null && prev != linker) {
      throw new IllegalStateException("scheduler program attached twice");
    }
    programLinker = linker;
  }

  public Linker programLinker() {
    return programLinker;
  }

  public List<Fiber> fibersSnapshot() {
    synchronized (RtsLock.LOCK) {
      return new ArrayList<>(registry);
    }
  }

  /**
   * D-117: scan the registry under {@link RtsLock#LOCK} for a live timer
   * waiter on {@code ts} without copying the registry. The foreign-wait
   * beat calls this on every beat; the old {@link #fibersSnapshot} copy
   * allocated O(registry) garbage per beat.
   */
  boolean hasUnmaskedTimerWaiter(TimerService ts) {
    synchronized (RtsLock.LOCK) {
      for (Fiber g : registry) {
        if (g.state == FiberState.BLOCKED
            && g.scheduler == this
            && g.blockedOn instanceof TimerService.Handle h
            && h.edge != null
            && g.waitToken == h.edge
            && h.fiber == g
            && h.edge.resource == ts) {
          return true;
        }
      }
      return false;
    }
  }

  public List<MessageThrowTo> throwToPendingSnapshot() {
    synchronized (throwToRequests) {
      return new ArrayList<>(throwToRequests.keySet());
    }
  }

  /**
   * Zero-copy frozen view over one epoch's census array (w289-e04):
   * replaces the per-epoch {@code ArrayList} copy with a view over the
   * single {@code Fiber[]} build, so a cache miss allocates one array
   * and one tiny view instead of an array plus a list plus its backing
   * store. {@link java.util.AbstractList} mutators throw
   * {@link UnsupportedOperationException}, hardening the read-only
   * contract the old shared {@code ArrayList} relied on by convention
   * (a caller mutating it would have corrupted the cache for everyone).
   */
  static final class FrozenFiberList extends java.util.AbstractList<Fiber> {
    private final Fiber[] fibers;

    FrozenFiberList(Fiber[] fibers) {
      this.fibers = fibers;
    }

    @Override
    public Fiber get(int index) {
      if (index < 0 || index >= fibers.length) {
        throw new IndexOutOfBoundsException("index " + index + " size " + fibers.length);
      }
      return fibers[index];
    }

    @Override
    public int size() {
      return fibers.length;
    }
  }

  /**
   * Lock-free census-hit condition (w289-e04): the Wave-34K arm fires
   * only on the locked path, so a hit may skip the lock only when no
   * pass is owed (single-cap with a DONE backlog at threshold must take
   * the locked path to arm {@link Weak#requestPass} exactly once).
   */
  private boolean censusArmOwedVolatile() {
    return singleCap
        && listThreadsObserved
        && unclassifiedDoneSinceCensus >= DONE_CENSUS_THRESHOLD;
  }

  /**
   * M1 census accessor: spawn-ordered census-eligible fibers. Every
   * registered fiber starts eligible and all non-DONE fibers stay eligible;
   * only a DONE fiber whose last published collection left it unretained is
   * excluded. The registry is never pruned here. The snapshot covers
   * {@link #censusEligible}, which only ever holds eligible fibers (a fiber
   * that turned DONE since the last publication still reads eligible), so
   * repeated scans are proportional to the eligible set, never to completed
   * history. w289-e04: unchanged-epoch reads hit the volatile cache
   * lock-free; builds take {@link RtsLock#LOCK}.
   */
  List<Fiber> censusEligibleSnapshot() {
    // w289-e04 lock-free epoch hit: seqlock-read the volatile cache --
    // epoch before and after, cache fields between. A concurrent bump
    // (spawn/termination under RtsLock.LOCK) clears the cache fields and
    // advances the epoch, so any racing read fails a confirm and falls
    // through to the locked build; a confirmed hit therefore observed
    // one whole epoch's array. No list rebuild, no lock acquisition.
    long epoch = threadCensusEpoch;
    Fiber[] fibers = cachedCensusFibers;
    List<Fiber> view = cachedCensusView;
    if (fibers != null
        && view != null
        && cachedCensusEpoch == epoch
        && threadCensusEpoch == epoch) {
      if (!listThreadsObserved) {
        listThreadsObserved = true;
      }
      if (!censusArmOwedVolatile()) {
        return view;
      }
      // A pass is owed: fall through to the locked path to arm it.
    }
    synchronized (RtsLock.LOCK) {
      // Wave 34K: any listThreads census read observes; arm one owed pass when
      // enough DONE fibers piled up since the last published collection (the
      // first listThreads call after a silent DONE backlog).
      listThreadsObserved = true;
      maybeRequestDoneCensusLocked();
      // W21-3 epoch cache: reuse the snapshot array while membership is
      // unchanged, avoiding ArrayList rebuilds across repeated listThreads#
      // calls. The returned list is read-only for callers (ThreadObserveOps
      // only iterates); membership changes bump the epoch and clear it.
      // w289-e04: the cache is one Fiber[] plus a frozen view (no list copy).
      long now = threadCensusEpoch;
      if (cachedCensusFibers != null && cachedCensusEpoch == now) {
        return cachedCensusView;
      }
      Fiber[] snap = censusEligible.toArray(new Fiber[0]);
      List<Fiber> frozen = new FrozenFiberList(snap);
      // Publish epoch first, then the cache fields (volatile stores in
      // program order): a lock-free reader that sees the array also sees
      // its epoch (see the seqlock read above).
      cachedCensusEpoch = now;
      cachedCensusFibers = snap;
      cachedCensusView = frozen;
      return frozen;
    }
  }

  /**
   * W29B: epoch-cached canonical holder snapshot for {@code listThreads#}.
   * Resolves the same {@link #censusEligible} membership as {@link
   * #censusEligibleSnapshot} through the H4 sole creation site ({@link
   * ThreadId#forFiber}) once per epoch; the returned array is scheduler-
   * owned and MUST be cloned by the caller before escaping (one intrinsic
   * {@code clone} arraycopy), so every call still observes a fresh,
   * independent frozen array. Takes {@link RtsLock#LOCK} (reentrant with
   * {@link #censusEligibleSnapshot}).
   */
  Object[] threadIdSnapshot() {
    // w289-e04 lock-free epoch hit (same seqlock read as
    // censusEligibleSnapshot): a confirmed hit returns the cached array
    // with no lock acquisition and no clone -- the caller still clones
    // before escaping, exactly as on the locked path.
    long epoch = threadCensusEpoch;
    Object[] tids = cachedTidSnapshot;
    if (tids != null
        && cachedCensusEpoch == epoch
        && threadCensusEpoch == epoch) {
      if (!listThreadsObserved) {
        listThreadsObserved = true;
      }
      if (!censusArmOwedVolatile()) {
        return tids;
      }
      // A pass is owed: fall through to the locked path to arm it.
    }
    synchronized (RtsLock.LOCK) {
      // Wave 34K: the epoch-cache fast path bypasses censusEligibleSnapshot, so
      // observe and arm here too (same single-cap/threshold rule; idempotent).
      listThreadsObserved = true;
      maybeRequestDoneCensusLocked();
      long now = threadCensusEpoch;
      if (cachedTidSnapshot != null && cachedCensusEpoch == now) {
        return cachedTidSnapshot;
      }
      // w289-e04: build straight from censusEligible under this one lock
      // section (was a nested censusEligibleSnapshot(): a reentrant lock
      // acquisition plus a throwaway ArrayList copy per epoch miss).
      // The same pass populates the fiber cache, so a following
      // censusEligibleSnapshot hits lock-free instead of rebuilding.
      Fiber[] snap = censusEligible.toArray(new Fiber[0]);
      Object[] built = new Object[snap.length];
      for (int i = 0; i < snap.length; i++) {
        Fiber fib = snap[i];
        ThreadId tid = fib.threadId;
        if (tid == null || tid.fiber != fib) {
          tid = ThreadId.forFiber(fib);
        }
        built[i] = tid;
      }
      cachedCensusEpoch = now;
      cachedCensusFibers = snap;
      cachedCensusView = new FrozenFiberList(snap);
      cachedTidSnapshot = built;
      return built;
    }
  }

  /**
   * W21-3: bump the thread-census epoch and drop the cached snapshot.
   * Caller holds {@link RtsLock#LOCK}. Spawn and termination sites call
   * this so a terminated fiber is never retained in a stale snapshot
   * (the cache reference is cleared immediately, INV-HEAP-002).
   */
  private void bumpThreadCensusLocked() {
    // w289-e04: clear the cache fields before advancing the volatile
    // epoch, so a lock-free seqlock reader racing this bump either sees
    // the cleared cache (and falls through to the locked build) or
    // fails its post-read epoch confirm -- never a stale epoch's array.
    cachedCensusFibers = null;
    cachedCensusView = null;
    cachedTidSnapshot = null;
    threadCensusEpoch++;
  }

  /**
   * Wave 34K demand-driven arm: when a {@code listThreads} census read has
   * been served and enough DONE fibers are still unclassified since the last
   * published collection, owe one {@link Weak} pass for the next BLOCK/YIELD
   * boundary. Single-cap only: {@link #serviceBlockBoundaryPass} and {@link
   * #serviceYieldBoundaryPass} never service a pass on multi-cap, so arming
   * there would strand a dangling {@code pendingPass}. Idempotent. Caller
   * holds {@link RtsLock#LOCK}.
   */
  private void maybeRequestDoneCensusLocked() {
    if (singleCap
        && listThreadsObserved
        && unclassifiedDoneSinceCensus >= DONE_CENSUS_THRESHOLD) {
      Weak.requestPass();
    }
  }

  /**
   * Wave 34K: publish one registered fiber DONE and account it toward the
   * next demand-driven census. Counts exactly one unclassified DONE per fiber:
   * only when the transition is fresh ({@code RUNNING/BLOCKED/READY ->
   * DONE}), the fiber opts into scheduler dispatch ({@link Fiber#yieldToScheduler},
   * false only for upcall fibers, which census-drain through {@code
   * finishUpcallFiber}/pool checkin instead), and the fiber is still census
   * eligible (detached, foreign, or already-removed fibers never count).
   * Still bumps the epoch exactly like before. Caller holds {@link
   * RtsLock#LOCK}.
   */
  private void publishDoneLocked(Fiber f) {
    boolean freshDone = f.state != FiberState.DONE;
    f.state = FiberState.DONE;
    if (freshDone && f.yieldToScheduler && f.inCensusEligible && f.scheduler == this) {
      unclassifiedDoneSinceCensus++;
      maybeRequestDoneCensusLocked();
    }
    bumpThreadCensusLocked();
    // Note [Safe adjustor child settlement] capture+settle: snapshot
    // the outcome and post/fork in this same lock section, before any
    // caller releaseDoneStorage() can clear the parked handoff slot.
    // Map removal under the lock is the exactly-once lifecycle claim;
    // posting is a pure inbox append and the raised fork only
    // allocates/enqueues a fiber — no guest code, exit, or recursive
    // drive runs under the lock.
    MallocOps.AdjustorSettle adj = adjustorSettles.remove(f);
    if (adj != null) {
      // Terminal publication detach: the child's distinct bound
      // task is detached/unregistered in this same lock section,
      // before the settle posts or forks the terminal fiber, so
      // no outcome leaves the DONE child bound or registered.
      detachAdjustorBoundLocked(f);
      adj.settleLocked(this);
    }
  }

  /** Wave 34K test seam: unclassified DONE backlog (caller holds no lock). */
  int unclassifiedDoneSinceCensusForTest() {
    synchronized (RtsLock.LOCK) {
      return unclassifiedDoneSinceCensus;
    }
  }

  /** W21-3 test seam: current thread-census epoch (caller holds the lock or not). */
  long threadCensusEpochForTest() {
    synchronized (RtsLock.LOCK) {
      return threadCensusEpoch;
    }
  }

  /**
   * M1 census epoch support: open a single-use publication generation,
   * superseding earlier un-published epochs. Takes {@link RtsLock#LOCK}.
   */
  long censusOpenEpoch() {
    synchronized (RtsLock.LOCK) {
      return ++censusEpoch;
    }
  }

  /**
   * Cold evidence-shape refusals for {@link #censusPublish} (B3): the
   * string-concat diagnostics live out of line. Same texts.
   */
  private static IllegalArgumentException faultCensusLengths(int owners, int fibers, int retained) {
    return new IllegalArgumentException(
        "censusPublish: evidence lengths disagree (owners " + owners
            + ", fibers " + fibers + ", retained " + retained + ")");
  }

  /** Cold null-owner refusal for {@link #censusPublish} (B3): same text, out of line. */
  private static IllegalArgumentException faultCensusNullOwner(int i) {
    return new IllegalArgumentException("censusPublish: null owner at " + i);
  }

  /**
   * M1 census publication: apply staged evidence from one successful semantic
   * collection. The generation check and the eligibility update are atomic
   * under {@link RtsLock#LOCK}: a superseded generation returns {@code false}
   * and preserves the old eligibility. Otherwise, for each captured index, a
   * fiber captured DONE becomes eligible exactly when {@code retained[i]} is
   * true, a fiber captured non-DONE resets to eligible, and uncaptured fibers
   * keep their prior eligibility.
   *
   * <p>W5-3: the registry itself is never pruned (a DONE fiber published
   * unretained stays captured so a later finalizer-resurrected holder still
   * resolves through the snapshot owner index). Eligibility membership is
   * rebuilt in place under the same atomic section, so a superseded
   * generation or failed validation still mutates nothing.
   *
   * @return {@code true} exactly when the census changed
   * @throws NullPointerException when {@code snap} or {@code retained} is null
   * @throws IllegalArgumentException when the evidence lengths disagree or an
   *     owner is null (caller bug; nothing is applied)
   */
  boolean censusPublish(long generation, RootSnapshot snap, boolean[] retained) {
    if (snap == null) {
      throw new NullPointerException("censusPublish snapshot");
    }
    if (retained == null) {
      throw new NullPointerException("censusPublish retained");
    }
    synchronized (RtsLock.LOCK) {
      if (generation != censusEpoch) {
        return false;
      }
      List<Fiber> owners = snap.fiberOwners();
      List<RootSnapshot.FiberRoots> fibers = snap.fibers();
      if (owners.size() != fibers.size() || retained.length != fibers.size()) {
        throw faultCensusLengths(owners.size(), fibers.size(), retained.length);
      }
      for (int i = 0; i < fibers.size(); i++) {
        Fiber f = owners.get(i);
        if (f == null) {
          throw faultCensusNullOwner(i);
        }
        if (fibers.get(i).state == FiberState.DONE) {
          censusEligibility.put(f, retained[i]);
        } else {
          censusEligibility.remove(f);
        }
      }
      for (Fiber prev : censusEligible) {
        prev.inCensusEligible = false;
      }
      censusEligible.clear();
      for (Fiber reg : registry) {
        if (reg.state != FiberState.DONE || censusEligibility.getOrDefault(reg, Boolean.TRUE)) {
          censusEligible.add(reg);
          reg.inCensusEligible = true;
        }
      }
      // Wave 34K: a published semantic collection classifies every DONE fiber
      // (retained or dropped alike), so the unclassified backlog empties even
      // when every DONE fiber stays retained — no infinite re-trigger loop.
      unclassifiedDoneSinceCensus = 0;
      // W21-3: eligibility changed; drop the cached snapshot.
      bumpThreadCensusLocked();
      return true;
    }
  }

  /**
   * The {@code enabled_capabilities} data cell (Goal 0028): a stable
   * 4-byte u32 LE holding this scheduler's capability count,
   * readable at offset 0 through the compiled data label. The bytes
   * are fixed at construction in a read-only automatic-lifetime copy
   * ({@code NativeSegment.readOnlyBytes}): no closeable arena leaks
   * (Arena.ofAuto reclaims with reachability; ofShared would not),
   * and every word32 store through the address refuses. The {@code
   * Addr} strongly retains its segment, so a retained address stays
   * readable.
   */
  final Addr enabledCapabilitiesCell;

  /**
   * The calling fiber's scheduler's {@code enabled_capabilities}
   * cell address. Explicitly scheduler-relative: no host GHC RTS
   * symbol exists on the JVM and no count is hardcoded. Refuses
   * loudly without a scheduler-bound fiber. Public because
   * loader-hosted generated code calls it (same as the fd legs).
   */
  public static Addr enabledCapabilitiesOf(Fiber f) {
    if (f == null || f.scheduler == null) {
      throw new IllegalStateException(
          "REFUSED: enabled_capabilities needs a scheduler-bound fiber");
    }
    return f.scheduler.enabledCapabilitiesCell;
  }

  /** Legacy embedded constructor: {@link #EMBEDDED_ALLOC_LIMIT_GRACE}. */
  public Scheduler(int ncaps) {
    this(ncaps, EMBEDDED_ALLOC_LIMIT_GRACE);
  }

  /**
   * Configured constructor (the packaged {@code JarMain} lane): the
   * caller supplies the already-validated allocation-limit grace in
   * bytes; it is retained immutably for the scheduler's life. A
   * non-positive grace refuses fail-closed.
   */
  Scheduler(int ncaps, long allocLimitGrace) {
    if (ncaps < 1) {
      throw new IllegalArgumentException("ncaps");
    }
    if (allocLimitGrace <= 0) {
      throw new IllegalArgumentException("allocLimitGrace");
    }
    this.allocLimitGrace = allocLimitGrace;
    // w263b-02: committed fast regime — both gates always armed.
    this.fastRuntimeAtInit = true;
    this.handoffSlotArmed = true;
    if (ncaps > 1) {
      // W13-0: starting with a second capability ends single-capability
      // speculation at a global safepoint (idempotent; later starts are free).
      RtsSwitchPoints.invalidateSingleCapability();
    }
    this.configuredStackLimit = lastRootStackLimit;
    for (int i = 0; i < ncaps; i++) {
      Capability c = new Capability(i);
      c.scheduler = this;
      caps.add(c);
    }
    // Wave 29BD: capabilities are never added or removed after this point,
    // so the structural size check is a construction-time constant.
    this.singleCap = (caps.size() == 1);
    byte[] count = new byte[] {
      (byte) ncaps, (byte) (ncaps >>> 8), (byte) (ncaps >>> 16), (byte) (ncaps >>> 24)};
    this.enabledCapabilitiesCell = NativeSegment.readOnlyBytes(count).addr(0);
    this.async = caps.get(0).async;
    this.timeoutQueue = new TimeoutOps.Queue(this);
    this.sparks = new SparkPool(ncaps, trace);
    for (Capability c : caps) {
      c.sparks = sparks;
    }
  }

  /** Driver-visible exit status (R-7); {@link Abi#EXIT_FAULT} after carrier Exception. */
  public int exitStatus() {
    return exitStatus;
  }

  /** Attach a timer service; {@link #step()} polls {@link TimerService#fireDue()}. */
  public void attachTimers(TimerService ts) {
    // W24x: attaching an idle timer service no longer ends single-fiber
    // unbounded speculation: every production --io program attaches one at
    // startup, and an empty deadline queue cannot interrupt a loop
    // (fireDue is a no-op until a deadline arms). The invalidation point
    // is the first arm: TimerService.arm invalidates before the fiber
    // parks on the deadline, so a genuinely armed timeout still forces
    // the next backedge onto the heap lane and the round-robin fallback.
    this.timers = ts;
  }

  /**
   * Return the attached timer service, or null when none is attached
   * (Goal 0024 D1: compiled {@code delay#} lookup, no behavior change).
   */
  public TimerService timers() {
    return timers;
  }

  /**
   * Wave 29AZ armed-timeout set (never null; empty until the first
   * {@code System.Timeout.timeout} fast-path arm).
   */
  TimeoutOps.Queue timeoutQueue() {
    return timeoutQueue;
  }

  /** Attach NIO wait/device; {@link #step()} polls {@link NioWait#poll()}. */
  public void attachNio(NioWait wait) {
    this.nio = wait;
  }

  /**
   * Allocate one fiber id from the int domain (from 1). Lock-free (W4-6):
   * safe with or without {@link RtsLock#LOCK}. Refuses with
   * {@link IllegalStateException} at {@link Integer#MAX_VALUE} instead of
   * wrapping (H2 exhaustion guard): ids are never reused and never negative.
   */
  private int allocId() {
    // Fast-path refusal before consuming: at MAX_VALUE no id is issued and
    // the counter stays put (H2 exhaustion guard).
    if (nextId == Integer.MAX_VALUE) {
      throw new IllegalStateException("thread id space exhausted");
    }
    int n = (int) NEXT_ID_VH.getAndAdd(this, 1);
    if (n == Integer.MAX_VALUE) {
      // A racy arrival consumed the last slot concurrently: restore the
      // counter (ids never wrap to negative) and refuse.
      NEXT_ID_VH.set(this, Integer.MAX_VALUE);
      throw new IllegalStateException("thread id space exhausted");
    }
    return n;
  }

  /**
   * Lower-level fiber spawn for tests and scaffolding: a bare RUNNING fiber
   * with {@code Stop.frame(0, 0)} and no entry. The id is allocated under
   * {@link RtsLock#LOCK} together with publication (H2). Production fork
   * paths must use {@link #forkConfigured}, which configures entry, apply
   * state, mask, affinity, and the canonical handle BEFORE the fiber becomes
   * visible to dequeuing carriers.
   */
  public Fiber newFiber(int cap) {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.capId = cap;
    f.yieldToScheduler = true;
    f.asyncHarness = caps.get(cap).async;
    f.scheduler = this;
    f.state = FiberState.RUNNING;
    f.pushInfo(Stop.frame(0, 0));
    // Wave 19 Track 4: record the spawn before publication; the second
    // fiber ends single-fiber unbounded speculation at a global safepoint.
    RtsSwitchPoints.noteFiberSpawned();
    synchronized (RtsLock.LOCK) {
      f.id = allocId();
      registry.add(f);
      censusEligible.add(f);
      f.inCensusEligible = true;
      bumpThreadCensusLocked();
      enqueueLocked(f);
      if (recordTrace) {
        trace.add("spawn " + f.id + " cap=" + cap);
      }
    }
    return f;
  }

  /**
   * The stack limit configured for roots on this scheduler (D-075/D-076:
   * upcall and shutdown-flush fibers inherit this instead of a private
   * literal, so callbacks keep the program's stack shape).
   */
  int configuredStackLimit() {
    return configuredStackLimit;
  }

  void setConfiguredStackLimit(int limit) {
    if (limit > 0) {
      configuredStackLimit = limit;
    }
  }

  static int lastRootStackLimit() {
    return lastRootStackLimit;
  }

  Fiber newUpcallFiber() {
    // D-075: inherit the configured limit instead of a private literal, so
    // foreign-export callbacks keep the program's stack shape (forks inside
    // the callback inherit it via forkConfigured).
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, configuredStackLimit, false);
    f.capId = 0;
    f.yieldToScheduler = false;
    f.mask = Abi.UNMASKED;
    f.osBound = true;
    f.asyncHarness = caps.get(0).async;
    f.scheduler = this;
    f.state = FiberState.RUNNING;
    // Wave 19 Track 4: a foreign-callback fiber is a second Haskell fiber
    // for unbounded speculation; record before publication.
    RtsSwitchPoints.noteFiberSpawned();
    synchronized (RtsLock.LOCK) {
      f.id = allocId();
      f.threadId = ThreadId.forFiber(f);
      registry.add(f);
      censusEligible.add(f);
      f.inCensusEligible = true;
      bumpThreadCensusLocked();
    }
    return f;
  }

  void finishUpcallFiber(Fiber f) {
    synchronized (RtsLock.LOCK) {
      f.state = FiberState.DONE;
      // Upcall fibers never park on a throwTo wait in production; drop any
      // edge defensively without touching lane-visible wait state.
      unlinkThrowToWaiter(f.blockedOn, f);
      registry.remove(f);
      censusEligible.remove(f);
      f.inCensusEligible = false;
      // W21-3: invalidate immediately so a stale snapshot never retains this fiber.
      bumpThreadCensusLocked();
    }
    // D-176: an upcall fiber that dies with a throwTo sender parked on it
    // must ack that sender ("dead") and make it runnable, or the sender
    // stays BLOCKED forever. DONE is already published above (targetDone
    // true), and ackThrowers takes RtsLock reentrantly via the same global
    // lock, so no new lock order is introduced: matching runOne's
    // DONE + ackThrowers sequence.
    ackThrowers(f, "dead");
  }

  /**
   * Note [Safe adjustor child settlement]: configure a safe-adjustor
   * callback child on {@code caller}'s capability WITHOUT publishing it
   * (no registry, queue, or settle-map entry yet), so the caller can
   * park atomically before the child becomes visible. The heap-stack
   * shape mirrors the synchronous upcall application exactly:
   * {@code Stop(0,1)}, the adjustor finish frame, one
   * {@link ApplyFrame#ref()} per surplus argument, and the adjustor
   * enter frame over {@code boxedArgs[0]}; the closure rides {@code r[0]}
   * (refArgs 1 on every frame, so checking live-extent admits it).
   * Returns null on stack-reserve refusal (nothing published, no root
   * taken). Reserve covers the complete checked push count: Stop and
   * finish frames (1 ref each) plus two slots (ref + Info) per
   * argument frame = {@code 2n + 2} refs for n &ge; 1 (2 for n = 0),
   * so unchecked {@code pushRefFrame} stores can never pass the bank
   * end inside the caller's stack limit.
   *
   * <p>Masking/binding follow pinned {@code rts_inCall} /
   * {@code scheduleWaitThread}: the callback is a fresh initially
   * UNMASKED TSO (the suspended safe-call parent stays
   * uninterruptible on its lane edge, so async delivery to the
   * parent lands only after the call returns), never a copy of the
   * caller's mask, bound to its incall task. Binding here attaches
   * a DISTINCT fresh {@link BoundTask} per child to the CURRENT
   * carrier (the thread dispatching the caller, which is the
   * caller's bound carrier when the caller is bound and the
   * capability carrier otherwise) and registers it before the
   * child is ever enqueued ({@link #publishAdjustorChild}), so
   * exact dequeue eligibility (see
   * {@link #eligibleOnCurrentCarrierLocked} and
   * {@link #driveAdjustorChildInline}) admits the child only on
   * that carrier and {@code isCurrentThreadBound} inside the
   * callback is truly bound. No second carrier, thread, or
   * recursive step is created: nested children each get their own
   * task on the same carrier thread, and the outermost waiting
   * task is woken through the settle chain (see
   * {@link #enqueueLocked(Capability, Fiber)}). The task is
   * detached and unregistered at terminal publication
   * ({@link #publishDoneLocked}), on preparation/publication
   * rollback ({@link #rollbackAdjustorChildLocked}), and at
   * shutdown ({@link #detachAdjustorLocked}). A virtual-thread
   * current carrier refuses (null, nothing bound or registered):
   * a bound carrier must be a platform thread, as at startup.
   */
  Fiber prepareAdjustorChild(Fiber caller, Object closure, Object[] boxedArgs) {
    int cap = caller.capId;
    if (cap < 0 || cap >= caps.size()) {
      return null;
    }
    Fiber f =
        Fiber.newPooledScheduledFiber(this, cap, Abi.DEFAULT_FUEL, caller.stackLimit(), caller.checking);
    f.capId = cap;
    f.mask = Abi.UNMASKED;
    f.osBound = false;
    f.scheduler = this;
    f.asyncHarness = caps.get(cap).async;
    f.yieldToScheduler = true;
    f.state = FiberState.RUNNING;
    if (!f.reserve(0, Math.max(2, 2 * boxedArgs.length + 2))) {
      return null;
    }
    f.pushInfo(Stop.frame(0, 1));
    if (boxedArgs.length == 0) {
      f.pushInfo(MallocOps.adjustorFinishFrame());
      f.writeHandoffRef0(closure);
      f.next = MallocOps.adjustorFinishFrame();
    } else {
      f.pushInfo(MallocOps.adjustorFinishFrame());
      for (int i = boxedArgs.length - 1; i >= 1; i--) {
        f.pushRefFrame(boxedArgs[i], ApplyFrame.ref());
      }
      f.pushRefFrame(boxedArgs[0], MallocOps.adjustorEnterFrame());
      f.writeHandoffRef0(closure);
      f.next = MallocOps.adjustorEnterFrame();
    }
    // Bind LAST, after every fallible stack step: attach a distinct
    // task to the current carrier and register it (under RtsLock)
    // before the child can be published/enqueued by anyone.
    Thread carrier = Thread.currentThread();
    if (carrier.isVirtual()) {
      return null;
    }
    BoundTask task = new BoundTask();
    f.osBound = true;
    try {
      task.attach(f, carrier);
      synchronized (RtsLock.LOCK) {
        registerBoundTaskLocked(f, task);
      }
    } catch (RuntimeException | Error bindFailed) {
      task.detach(carrier);
      task.detachIfCarrierDead();
      f.osBound = false;
      throw bindFailed;
    }
    return f;
  }

  /**
   * Detach and unregister a prepared/published adjustor child's
   * distinct bound task (caller holds {@link RtsLock#LOCK}; lock
   * order RtsLock -&gt; task monitor, as in
   * {@link #signalBoundCarrierLocked}). The attached carrier
   * detaches itself in the normal case (bound dispatch publishes
   * DONE on that carrier); a foreign publisher falls back to
   * dead-carrier detach and then clears {@code osBound} under the
   * lock, so no outcome leaves the child bound or registered.
   * Only ever called for adjustor children, whose registered
   * task is the distinct task attached in
   * {@link #prepareAdjustorChild}.
   */
  private void detachAdjustorBoundLocked(Fiber child) {
    BoundTask task = boundTasks.get(child);
    if (task == null) {
      return;
    }
    boundTasks.remove(child);
    if (!task.detach(Thread.currentThread())) {
      task.detachIfCarrierDead();
    }
    if (task.boundFiber() == child) {
      // Detach refused (foreign live carrier / outstanding work
      // this per-child task never acquires): drop the flag under
      // the lock so dequeue eligibility and
      // BoundTask#isCurrentThreadBound both fail closed. The task
      // itself is discarded with the settle.
      child.osBound = false;
    }
  }

  /**
   * Roll back a prepared-but-unpublished (or partially published)
   * adjustor child whose park/publish failed: dequeue it (incl. a
   * stashed direct handoff), abandon any settle-map entry without
   * posting (the caller's refusal path owns the completion and
   * the root release), detach/unregister its bound task, and
   * publish it DONE — all in the caller's {@link RtsLock#LOCK}
   * section. A never-published child is absent from registry/
   * census, so DONE publication is latch-only for it. Caller
   * holds {@link RtsLock#LOCK}.
   */
  void rollbackAdjustorChildLocked(Fiber child) {
    if (child == null) {
      return;
    }
    dequeueLocked(child);
    MallocOps.AdjustorSettle adj = adjustorSettles.remove(child);
    if (adj != null) {
      adj.abandonLocked();
    }
    detachAdjustorBoundLocked(child);
    publishDoneLocked(child);
  }

  /** Locking wrapper for {@link #rollbackAdjustorChildLocked}. */
  void rollbackAdjustorChild(Fiber child) {
    synchronized (RtsLock.LOCK) {
      rollbackAdjustorChildLocked(child);
    }
  }

  /** Wave 129 test seam: the registered bound task for {@code f}, or null. */
  BoundTask boundTaskForTest(Fiber f) {
    synchronized (RtsLock.LOCK) {
      return boundTasks.get(f);
    }
  }

  /**
   * Note [Bound carrier park admission]: a fiber dispatched on its
   * registered bound task runs on that task's carrier, which is not the
   * capability owner (safe-adjustor children are bound to the dispatching
   * carrier, nested children included). Park lanes whose owner discipline
   * admits only the capability carrier must therefore also admit the
   * fiber's own registered bound carrier — the same carrier dispatch
   * eligibility admits (see {@code eligibleOnCurrentCarrierLocked}) —
   * while every stranger thread still refuses. The registry lookup runs
   * under {@link RtsLock#LOCK} (its guard); the task-monitor probe inside
   * {@link BoundTask#isCurrentThreadBound} preserves the
   * {@code RtsLock -> task monitor} order.
   */
  boolean isBoundCarrierFor(Fiber f, Thread self) {
    synchronized (RtsLock.LOCK) {
      BoundTask task = boundTasks.get(f);
      return task != null && task.isCurrentThreadBound(f, self);
    }
  }

  /**
   * Publish a {@link #prepareAdjustorChild} fiber: id, canonical handle,
   * registry/census, settle-map registration, and run-queue enqueue in
   * one {@link RtsLock#LOCK} section (the caller already holds it across
   * park + publish, so no carrier can observe the child before the
   * caller is parked). The child's distinct bound task was
   * attached and registered before enqueue in
   * {@link #prepareAdjustorChild}; enqueue also signals the
   * outermost waiting task through the settle chain.
   */
  void publishAdjustorChild(Fiber child, MallocOps.AdjustorSettle settle) {
    RtsSwitchPoints.noteFiberSpawned();
    synchronized (RtsLock.LOCK) {
      child.id = allocId();
      child.threadId = ThreadId.forFiber(child);
      registry.add(child);
      censusEligible.add(child);
      child.inCensusEligible = true;
      bumpThreadCensusLocked();
      adjustorSettles.put(child, settle);
      settle.child = child;
      enqueueLocked(child);
      if (recordTrace) {
        trace.add("spawn " + child.id + " cap=" + child.capId);
      }
    }
  }

  /**
   * Note [Safe adjustor child settlement]: fork the scheduler-owned
   * terminal fiber for a raised callback settle. Caller holds
   * {@link RtsLock#LOCK} (from {@code publishDoneLocked}); this only
   * allocates a pooled fiber, stacks the payload above its terminal
   * frame (the semantic root transfer), registers it, and enqueues
   * it on the caller's capability — allocation takes only the bank
   * pool's leaf lock, which never acquires RtsLock, so the lock
   * order cannot invert. No guest code, exit, or scheduler pumping
   * runs here. If the terminal fiber cannot be prepared, publish
   * the tag-derived exit request directly (volatile store, overtake
   * semantics) so a raised callback never strands silently.
   */
  void forkAdjustorTerminalLocked(MallocOps.AdjustorSettle settle, int raiseMask) {
    Fiber caller = settle.caller;
    int cap = caller.capId;
    Fiber term = null;
    if (!stopped && cap >= 0 && cap < caps.size()) {
      MallocOps.AdjustorTerminalCode code =
          MallocOps.newAdjustorTerminalCode(settle.raisedTag());
      term =
          Fiber.newPooledScheduledFiber(
              this, cap, Abi.DEFAULT_FUEL, caller.stackLimit(), caller.checking);
      term.capId = cap;
      // See Note [Terminal exception masks] in MallocOps.
      term.mask = MallocOps.AdjustorTerminalCode.handlerMask(raiseMask);
      term.osBound = false;
      term.scheduler = this;
      term.asyncHarness = caps.get(cap).async;
      term.yieldToScheduler = true;
      term.state = FiberState.RUNNING;
      if (term.reserve(0, 2)) {
        term.pushInfo(Stop.frame(0, 1));
        term.pushInfo(code.frame());
        Object payload = settle.raisedPayload();
        term.writeHandoffRef0(payload);
        term.next =
            (payload instanceof Thunk || payload instanceof ApStack)
                ? ReEnter.frame()
                : code.frame();
      } else {
        term = null;
      }
    }
    if (term == null) {
      if (!stopped) {
        int code =
            HsException.STACK_OVERFLOW.equals(settle.raisedTag()) ? 2 : 1;
        exitRequest = new RuntimeExitControl.Request(code, false, RuntimeExitControl.Kind.EXIT);
      }
      return;
    }
    RtsSwitchPoints.noteFiberSpawned();
    term.id = allocId();
    term.threadId = ThreadId.forFiber(term);
    registry.add(term);
    censusEligible.add(term);
    term.inCensusEligible = true;
    bumpThreadCensusLocked();
    enqueueLocked(term);
    if (recordTrace) {
      trace.add("spawn " + term.id + " cap=" + term.capId);
    }
  }

  /**
   * Scheduler-scoped adjustor detach at shutdown (caller holds
   * {@link RtsLock#LOCK}): every live settle of this scheduler is
   * abandoned — root released exactly once, lane entry unlinked —
   * with no completion posted and no terminal fiber forked. Runs
   * in the shutdown sweep's lock section (and on the wedged-carrier
   * early return), so it is atomic against
   * {@code publishDoneLocked} capture under the same lock: a settle
   * is either captured-and-posted before detach (its lane entry is
   * unlinked here, its root already released at post) or abandoned
   * here and never posted afterward.
   */
  private void detachAdjustorLocked() {
    if (adjustorSettles.isEmpty() && MallocOps.ADJUSTOR_LANE.pending.isEmpty()) {
      return;
    }
    for (MallocOps.AdjustorSettle settle : adjustorSettles.values()) {
      settle.abandonLocked();
      if (settle.child != null) {
        detachAdjustorBoundLocked(settle.child);
      }
    }
    adjustorSettles.clear();
    MallocOps.ADJUSTOR_LANE.pending.removeIf(
        settle -> settle.caller.scheduler == this);
  }

  /**
   * Exact inline eligibility of a queued adjustor child on
   * {@code self}: its distinct task must be registered here and
   * {@link BoundTaskEligibility#queueBoundEligible} must hold
   * (osBound, attached fiber identity, attached carrier == self).
   * Caller holds {@link RtsLock#LOCK}.
   */
  private boolean adjustorChildEligibleLocked(Fiber child, Thread self) {
    BoundTask task = boundTasks.get(child);
    return task != null && BoundTaskEligibility.queueBoundEligible(child, task, self);
  }

  /**
   * Bound-carrier leg of Note [Safe adjustor child settlement]: when
   * the bound fiber is parked on a safe adjustor call and its child
   * waits on the capability run queue, this carrier — idle while it
   * waits — drives that one child inline. It claims the child under
   * {@link RtsLock#LOCK} by the ordinary dispatch marker (never by
   * binding the capability: the live cap owner keeps its binding, so
   * no second-carrier fault is possible, and the owner may equally
   * win the same dequeue on its next step). Dispatch and finish
   * reuse the bound-carrier machinery ({@link #dispatchBoundOnce}),
   * whose publication settles the child under the lock exactly as
   * on the owner path. Returns whether a child ran; a child that
   * blocks itself leaves the queue, so the next probe refuses and
   * the carrier waits on its own signal generation (no spin, no
   * recursive step).
   *
   * <p>Exact eligibility: only a child whose distinct bound task
   * is registered, still attached, and bound to THIS carrier
   * ({@link BoundTaskEligibility#queueBoundEligible}) may be
   * driven inline — on the direct-handoff stash and on the run
   * queue alike. A child bound to any other carrier is left
   * queued for its own carrier, never driven here.
   */
  private boolean driveAdjustorChildInline(Fiber bound) {
    Fiber child;
    Capability cap;
    synchronized (RtsLock.LOCK) {
      if (stopped || adjustorSettles.isEmpty()) {
        return false;
      }
      cap = caps.get(bound.capId);
      if (cap.dispatchingFiber != null || boundaryPermitBlocksLocked()) {
        return false;
      }
      child = null;
      Thread self = Thread.currentThread();
      if (directHandoff != null
          && directHandoff.capId == bound.capId
          && adjustorSettles.containsKey(directHandoff)
          && adjustorChildEligibleLocked(directHandoff, self)) {
        child = directHandoff;
        directHandoff = null;
      } else {
        for (java.util.Iterator<Fiber> it = cap.runq.iterator(); it.hasNext(); ) {
          Fiber queued = it.next();
          if (adjustorSettles.containsKey(queued)
              && adjustorChildEligibleLocked(queued, self)) {
            it.remove();
            child = queued;
            break;
          }
        }
      }
      if (child == null) {
        return false;
      }
      cap.dispatchingFiber = child;
      child.runQueueCap = -1;
    }
    try {
      dispatchBoundOnce(child);
    } catch (Throwable failure) {
      boundDispatchFaultSlow(child, failure);
    } finally {
      markDispatchEnd(cap, child);
    }
    // Note [Safe adjustor child settlement]: a callback that returned
    // BLOCK may strand a pending throwTo that the owner deferred while
    // the dispatch marker was held (an arrival after the final BLOCK
    // poll but before marker release is queued pending and the bound
    // callback is absent from the run queue, so the outer loop's own
    // pending check cannot see it). The marker is released now, so
    // apply the blocked-bound delivery protocol to the child itself:
    // delivery is atomic against the owner's enqueue-then-check under
    // RtsLock, and a requeued child is driven inline on the next outer
    // loop turn. A linked pending wake stays parked for its wake.
    deliverPendingToBlockedBound(child);
    return true;
  }

  /**
   * D-177: cross-scheduler throwTo park with a dead-target fast path. When
   * {@code target} is already DONE (or faulted) under the target
   * scheduler's lock, do NOT park {@code sender}: return {@code false} so
   * {@link KillThreadOps#killThread} returns {@link Abi#CONTINUE} (pinned
   * THROWTO_SUCCESS no-op, same fuel/safe-point rules as the
   * same-scheduler {@code "dead"} path) and leaves the sender unparked.
   * A live target parks via {@link ThrowToBlocker#arrangePark} (which now
   * zeroes {@code directDepth} per D-159) and returns {@code true}.
   */
  boolean parkCrossSchedulerThrowTo(Fiber sender, Fiber target, HsException ex) {
    final AsyncHarness h;
    final MessageThrowTo msg;
    final ThreadId targetGeneration;
    synchronized (RtsLock.LOCK) {
      // Dead-target fast path under the target scheduler's lock: matches
      // same-scheduler throwTo's targetDone("dead") rule.
      if (targetDone(target)) {
        return false;
      }
      Capability c = caps.get(target.capId);
      h = target.asyncHarness != null ? target.asyncHarness : c.async;
      msg = new MessageThrowTo(target, sender, ex, true);
      // Generation stamp captured atomically with the dead check above;
      // stamped onto the request before publication below (see AsyncReq).
      targetGeneration = target.threadId;
    }
    AsyncReq req = h.prepare(ex, throwToSource(sender), sender);
    req.targetGeneration = targetGeneration;
    ThrowToBlocker blocker = new ThrowToBlocker(this, msg, req, true);
    throwToRequests.put(msg, req);
    ThrowToBlocker.arrangePark(sender, blocker);
    return true;
  }

  /**
   * Cold validation refusals for {@link #forkConfigured} (B3): the
   * string-concat diagnostics live out of line so the per-fork validation
   * head keeps its inline budget. Same texts.
   */
  private static IllegalArgumentException faultForkMask(int mask) {
    return new IllegalArgumentException("forkConfigured: parent mask " + mask);
  }

  /** Cold entry-shape refusal for {@link #forkConfigured} (B3): same text, out of line. */
  private static IllegalArgumentException faultForkRefArgs(int refArgs) {
    return new IllegalArgumentException("forkConfigured: entry refArgs " + refArgs
        + " (need exactly 1)");
  }

  /** Cold capability refusal for {@link #forkConfigured} (B3): same text, out of line. */
  private static IllegalArgumentException faultForkCap(int cap) {
    return new IllegalArgumentException("forkConfigured: cap " + cap);
  }

  /**
   * Frozen configured fork allocator (H2; ADR 0023 decision 8 as corrected).
   * Spawns a child of {@code parent} that is fully configured BEFORE
   * publication, so no dequeuing carrier can observe a half-built child
   * (a null {@code next} would otherwise become {@code Stop} under
   * {@link #runOne} and finish the child before its body is installed).
   *
   * <p>Validates BEFORE id assignment and before ANY registry/queue/trace
   * mutation (all {@link IllegalArgumentException}, no observable mutation):
   * null or foreign {@code parent} (owner check: {@code parent.scheduler}
   * must be this scheduler); a parent mask outside {@link Abi#UNMASKED},
   * {@link Abi#MASKED_UNINTERRUPTIBLE}, {@link Abi#MASKED_INTERRUPTIBLE};
   * null {@code entry}; an entry whose {@code refArgs} is not exactly 1
   * (the allocator installs exactly one ref arg; 0 would leave the action
   * untraced, more would leave null lanes); null {@code action} (a
   * non-closure action is allowed and faults the CHILD at dispatch,
   * native-faithful — the parent must not fail for it); {@code cap} outside
   * {@code [0, caps.size())}.
   *
   * <p>Configures pre-publish: fresh stack at the parent's limit (D-049) +
   * {@code Stop.frame(0, 0)};
   * RUNNING; empty async queue; {@code blockedOn}/{@code waitToken} null
   * (fresh fibers carry no park/wait tokens); mask copied from the parent
   * (local 0/1/2 encoding IS the inherited BLOCKEX|INTERRUPTIBLE state,
   * never fresh); {@code deviceErrno} 0; label null; {@code capabilityLocked}
   * from the flag and {@code osBound} false (plain and forkOn# children are
   * always unbound — H1); entry via {@code next} with the action staged in
   * the parked handoff slot (W14-2: the child starts unmounted with zero
   * scratch bytes; the dispatch mount restores it to {@code r[0]}, so entry
   * code still runs first at dispatch with explicit apply state);
   * cap ownership + harness; deferred switch ({@code yieldToScheduler}).
   * Then, in ONE {@link RtsLock#LOCK} release: id allocation (shared
   * exhaustion-guarded domain), canonical handle installation ({@link
   * ThreadId#forFiber}; reentrant), registry add, run-queue-end enqueue,
   * and the {@code spawn <id> cap=<cap>} trace line.
   *
   * @return the published child; its canonical holder is {@code child.threadId}
   */
  Fiber forkConfigured(Fiber parent, Info entry, Object action, int cap,
      boolean capabilityLocked) {
    if (parent == null) {
      throw new IllegalArgumentException("forkConfigured: null parent");
    }
    if (parent.scheduler == null || parent.scheduler != this) {
      throw new IllegalArgumentException("forkConfigured: parent not owned by this scheduler");
    }
    if (parent.mask != Abi.UNMASKED
        && parent.mask != Abi.MASKED_UNINTERRUPTIBLE
        && parent.mask != Abi.MASKED_INTERRUPTIBLE) {
      throw faultForkMask(parent.mask);
    }
    if (entry == null) {
      throw new IllegalArgumentException("forkConfigured: null entry");
    }
    if (entry.refArgs != 1) {
      throw faultForkRefArgs(entry.refArgs);
    }
    if (action == null) {
      throw new IllegalArgumentException("forkConfigured: null action");
    }
    if (cap < 0 || cap >= caps.size()) {
      throw faultForkCap(cap);
    }
    // Slice G checkout + ThreadId lifetime publication (See Note [ThreadId
    // Lifetime Retirement] in ThreadId): carrier acquire, shell reset (memo
    // cut, id zeroed), bank mount, fresh id allocation, canonical holder
    // mint, entry configuration, registry/census, and run-queue publication
    // are ONE RtsLock section. A racing killThread resolves either before
    // this section (old holder authentic-retired: pinned no-op) or after it
    // (new holder canonical, already runnable) — the checkout gap in which
    // a stale-id holder could be minted or installed no longer exists.
    // Lock order inside the section is RtsLock -> pool leaf locks, matching
    // maybeRecycleCarrier check-in. The minted holder is captured into
    // f.threadId before enqueueLocked publishes the child runnable, so the
    // fork result (ForkOps.spawn) denotes exactly this generation.
    Fiber f;
    synchronized (RtsLock.LOCK) {
      boolean recycledCarrier = false;
      f = null;
      // See Note [Scheduler Fast-Runtime Single Probe]: construction-sampled
      // flag first, so packaged runs skip the property-table locks entirely.
      if (fastRuntimeAtInit || isFastRuntime()) {
        Fiber shell = caps.get(cap).carrierPool.acquire(parent.stackLimit());
        if (shell != null) {
          shell.resetForCarrierReuse();
          // See Note [Initial stack banks on scheduled fibers] in Fiber.
          int initialSlots = Fiber.scheduledInitialSlots(parent.stackLimit());
          if (initialSlots == Fiber.INITIAL_BANK_SLOTS) {
            StackBankPool.BankPair banks = caps.get(cap).bankPool.acquire();
            if (banks != null) {
              shell.mountPooledBanks(banks.ws(), banks.rs());
            } else {
              shell.mountPooledBanks(
                  new long[Fiber.INITIAL_BANK_SLOTS], new Object[Fiber.INITIAL_BANK_SLOTS]);
            }
          } else {
            // The bank pool retains only default-sized pairs, so a larger
            // explicit reservation (or a sub-default limit) mounts fresh
            // sized banks on the recycled shell instead of shrinking it.
            shell.mountFreshInitialBanks(initialSlots);
          }
          f = shell;
          recycledCarrier = true;
        }
      }
      if (f == null) {
        // W20-3: short-lived forkIO fibers reuse default-sized overflow banks
        // from the capability pool when available (otherwise fresh).
        f =
            Fiber.newPooledScheduledFiber(this, cap, Abi.DEFAULT_FUEL, parent.stackLimit(), false);
        // Post-G/H phase attribution: a fresh fiber was allocated (either the
        // carrier pool missed/declined or pooling is off in this mode).
        RtsCounters.bumpCarrierPoolMiss();
      }
      f.capId = cap;
      f.mask = parent.mask;
      f.scheduler = this;
      f.asyncHarness = caps.get(cap).async;
      f.state = FiberState.RUNNING;
      f.yieldToScheduler = true;
      f.pushInfo(Stop.frame(0, 0));
      f.next = entry;
      // W14-2: the child starts unmounted (zero scratch bytes); stage the
      // entry action into the parked handoff slot — the dispatch mount
      // restores it to r[0] (entry carries exactly one ref arg).
      f.writeHandoffRef0(action);
      f.capabilityLocked = capabilityLocked;
      f.osBound = false;
      // Wave 19 Track 4: record the fork before publication; the second
      // fiber ends single-fiber unbounded speculation at a global safepoint.
      RtsSwitchPoints.noteFiberSpawned();
      // Slice G: a recycled shell keeps its registry membership (a DONE
      // fiber is never pruned) but consumes a fresh id and a fresh
      // canonical holder, so live fibers never share an id and the
      // holder invariant (holder.id == fiber.id) holds at every instant.
      f.id = allocId();
      f.threadId = ThreadId.forFiber(f);
      if (!recycledCarrier) {
        registry.add(f);
      }
      if (!f.inCensusEligible) {
        censusEligible.add(f);
        f.inCensusEligible = true;
      }
      bumpThreadCensusLocked();
      enqueueLocked(f);
      if (recordTrace) {
        trace.add("spawn " + f.id + " cap=" + cap);
      }
    }
    return f;
  }

  /**
   * Spawn a configured startup root on capability 0 (Goal 0024 D1).
   * Validates BEFORE id assignment and before ANY registry/queue/trace/
   * status-map mutation: {@code cap != 0}, {@code fuel <= 0}, {@code
   * stackLimit <= 0}, or null {@code entry} throw {@link
   * IllegalArgumentException} with no observable mutation. Otherwise
   * configures fuel/stack/checking, {@code Stop.frame(0, 1)}, entry, cap-0
   * ownership, explicit OS binding ({@code osBound}), and
   * yield-to-scheduler, then publishes atomically (id from the shared
   * exhaustion-guarded domain, registry, run queue, trace, status {@link
   * Abi#CONTINUE}) under {@link RtsLock#LOCK}. The binding is an explicit
   * startup-path decision: {@link Main#startBoundRoot} passes true and
   * attaches the main task (D-STARTUP-BIND closed for the --io bootstrap).
   *
   * <p>Wave 19 Track 4: public so compiler-tree checks can drive scheduled
   * dispatch; the validation contract in the body is unchanged.
   */
  public Fiber newRoot(int cap, long fuel, int stackLimit, boolean checking, Info entry,
      boolean osBound) {
    if (cap != 0) {
      throw new IllegalArgumentException("newRoot: single-capability scope requires cap 0");
    }
    if (fuel <= 0 || stackLimit <= 0) {
      throw new IllegalArgumentException("fuel and stack limit must be positive");
    }
    if (entry == null) {
      throw new IllegalArgumentException("newRoot entry");
    }
    Fiber f = Fiber.newScheduledFiber(fuel, stackLimit, checking);
    if (checking) {
      // Wave 28A: --check-live-extent single-fiber runs take every fuel
      // decrement and YIELD safe point at full sampling density.
      RtsSwitchPoints.invalidateSingleFiberUnbounded();
    }
    configuredStackLimit = stackLimit;
    if (osBound) {
      lastRootStackLimit = stackLimit;
    }
    f.capId = cap;
    f.yieldToScheduler = true;
    f.asyncHarness = caps.get(cap).async;
    f.scheduler = this;
    f.state = FiberState.RUNNING;
    f.pushInfo(Stop.frame(0, 1));
    f.next = entry;
    f.osBound = osBound;
    // Wave 19 Track 4: record the root before publication (the boot root is
    // spawn 1 and keeps the speculation; a second root ends it).
    RtsSwitchPoints.noteFiberSpawned();
    synchronized (RtsLock.LOCK) {
      f.id = allocId();
      registry.add(f);
      censusEligible.add(f);
      f.inCensusEligible = true;
      bumpThreadCensusLocked();
      enqueueLocked(f);
      if (recordTrace) {
        trace.add("spawn " + f.id + " cap=" + cap);
      }
      // Wave 29S: mark the root BEFORE the status publication so the
      // isRootFiber fast guard admits exactly the registered roots.
      f.isRootFiber = true;
      rootStatus.put(f, Abi.CONTINUE);
    }
    return f;
  }

  /**
   * Install the startup main task (Goal 0028 Hello slice). Startup-only:
   * the task must be attached to an OS-bound cap-0 root of THIS scheduler
   * and to the calling startup carrier, which must be a platform thread.
   * One-shot: a second install refuses. Foreign scheduler/root/cap/carrier
   * refuses. Guarded by {@link RtsLock#LOCK} (lock order RtsLock -&gt; task
   * monitor via the task accessors); package-visible for {@code Main} and
   * its checks. The installed task is registered in {@link #boundTasks},
   * so the dequeue paths enforce two-way affinity for the root (bound
   * fiber only on its carrier, no unbound work released onto it by a
   * HELPER search from the bound carrier); the shutdown flush stays
   * unbound on the same carrier and bound-carrier dispatch loops stay open.
   */
  void installMainTask(BoundTask task) {
    if (task == null) {
      throw new NullPointerException("installMainTask task");
    }
    Thread caller = Thread.currentThread();
    if (caller.isVirtual()) {
      throw new IllegalStateException("installMainTask: startup carrier must be a platform thread");
    }
    synchronized (RtsLock.LOCK) {
      if (mainTask != null) {
        throw new IllegalStateException("installMainTask: already installed");
      }
      Fiber bound = task.boundFiber();
      if (bound == null) {
        throw new IllegalStateException("installMainTask: task is not attached");
      }
      if (bound.scheduler != this) {
        throw new IllegalStateException("installMainTask: foreign scheduler root");
      }
      if (bound.capId != 0) {
        throw new IllegalStateException("installMainTask: root is not cap 0");
      }
      if (!bound.osBound) {
        throw new IllegalStateException("installMainTask: root is not OS-bound");
      }
      if (task.boundCarrier() != caller) {
        throw new IllegalStateException("installMainTask: foreign carrier");
      }
      mainTask = task;
      boundTasks.put(bound, task);
    }
  }

  /**
   * Register the bound task for {@code f} at bound-fork publication.
   * Caller holds {@link RtsLock#LOCK} (the same section that forks,
   * flags {@code osBound}, and attaches, so no dequeue can observe the
   * child unregistered). A conflicting existing registration refuses
   * without mutation.
   */
  void registerBoundTaskLocked(Fiber f, BoundTask task) {
    BoundTask prev = boundTasks.get(f);
    if (prev != null && prev != task) {
      throw new IllegalStateException("registerBoundTask: fiber already has a bound task");
    }
    boundTasks.put(f, task);
  }

  /**
   * Remove {@code task}'s registration for {@code f} (bound-carrier exit
   * or publication rollback). Identity-checked: a registration naming a
   * different task is left untouched. Caller holds {@link RtsLock#LOCK}.
   */
  void unregisterBoundTaskLocked(Fiber f, BoundTask task) {
    if (boundTasks.get(f) == task) {
      boundTasks.remove(f);
    }
  }

  /**
   * Roll back a bound-fork publication whose attach failed: dequeue the
   * child (including a stashed direct handoff), drop its bound-task
   * registration and {@code osBound} flag, and publish it DONE under the
   * same {@link RtsLock#LOCK} section, so it is never dispatched bound or
   * unbound. The fiber stays in the registry/census as a DONE fiber
   * (registries are never pruned; see {@link #publishDoneLocked}).
   * Caller holds {@link RtsLock#LOCK}.
   */
  void rollbackForkLocked(Fiber child) {
    dequeueLocked(child);
    boundTasks.remove(child);
    child.osBound = false;
    publishDoneLocked(child);
    if (recordTrace) {
      trace.add("fork-rollback " + child.id);
    }
  }

  /**
   * Dequeue eligibility of {@code f} on the calling carrier. Caller holds
   * {@link RtsLock#LOCK}. An unbound fiber is eligible on any carrier. A
   * bound fiber is eligible only on its attached task carrier
   * ({@link BoundTaskEligibility#queueBoundEligible}); an {@code osBound}
   * fiber with no registered task (a startup root before
   * {@link #installMainTask}, unreachable under the lock, or a corrupt
   * registration) fails closed on every carrier rather than falling back
   * to unbound dispatch.
   */
  private boolean eligibleOnCurrentCarrierLocked(Fiber f) {
    Thread self = Thread.currentThread();
    BoundTask task = boundTasks.get(f);
    if (task != null) {
      return BoundTaskEligibility.queueBoundEligible(f, task, self);
    }
    // One-way gate only: the startup main carrier is simultaneously the
    // root's bound carrier and the normal cap carrier, so an unbound
    // fiber must stay eligible on it (its children run there when the
    // root blocks). The symmetric release refusal is BoundTaskEligibility's
    // HELPER-search gate, for helper searches -- not this dequeue path.
    return !f.osBound;
  }

  /** The installed startup main task, or null before the startup path installs it. */
  BoundTask mainTask() {
    synchronized (RtsLock.LOCK) {
      return mainTask;
    }
  }

  /**
   * Raw last dispatch status of a startup root (Goal 0024 D1). Foreign or
   * non-root fibers (absent from the map) throw IllegalArgumentException.
   */
  int rootDispatchStatus(Fiber root) {
    synchronized (RtsLock.LOCK) {
      Integer st = rootStatus.get(root);
      if (st == null) {
        throw new IllegalArgumentException("rootDispatchStatus: foreign or non-root fiber");
      }
      return st;
    }
  }

  /** Record the raw status of a root dispatch; non-roots are never recorded. */
  private void recordRootStatus(Fiber f, int st) {
    // Wave 29S: 99.99% of fibers are never roots — skip the lock and the
    // IdentityHashMap probe entirely for them.
    if (!f.isRootFiber) {
      return;
    }
    synchronized (RtsLock.LOCK) {
      recordRootStatusLocked(f, st);
    }
  }

  /**
   * Wave 29S: lock-held half of {@link #recordRootStatus} for fused single-lock
   * epilogues. Caller holds {@link RtsLock#LOCK}. Keeps the exact
   * contains-then-put semantics (Goal 0024 D1 bit-for-bit).
   */
  private void recordRootStatusLocked(Fiber f, int st) {
    if (f.isRootFiber && rootStatus.containsKey(f)) {
      rootStatus.put(f, st);
    }
  }

  /**
   * Owner-only enqueue of a READY-eligible fiber (Decision 4 / O2T-2 / O2T-D2 /
   * OT-1). Package-private: foreign carriers must not call this. Refuses when
   * no carrier is bound ({@code owner == null}), when the calling thread is not
   * the bound {@link Capability#carrier} for {@code f.capId}, refuses
   * {@link FiberState#DONE}, and refuses {@link FiberState#BLOCKED} (live park /
   * live token). Wake enqueue happens only inside {@link #applyWake} under the
   * lock (inbox path).
   *
   * @return {@code true} if the fiber was enqueued (or already on the run
   *     queue); {@code false} if the call was refused (loud to the caller —
   *     not a trace-only side channel)
   */
  boolean ready(Fiber f) {
    synchronized (RtsLock.LOCK) {
      Capability c = caps.get(f.capId);
      Thread owner = c.carrier;
      if (owner == null) {
        if (recordTrace) {
          trace.add("ready-refuse-unbound " + f.id);
        }
        return false;
      }
      if (owner != Thread.currentThread()) {
        if (recordTrace) {
          trace.add("ready-refuse-foreign " + f.id);
        }
        return false;
      }
      if (f.state == FiberState.DONE) {
        if (recordTrace) {
          trace.add("ready-refuse-done " + f.id);
        }
        return false;
      }
      if (f.state == FiberState.BLOCKED || f.waitToken != null) {
        if (recordTrace) {
          trace.add("ready-refuse-blocked " + f.id);
        }
        return false;
      }
      if (enqueueLocked(f)) {
        if (recordTrace) {
          trace.add("ready " + f.id);
        }
      }
      return true;
    }
  }

  /**
   * Lock-held half of {@link #ready} for fused single-section epilogues.
   * Caller holds {@link RtsLock#LOCK}. See Note [Fused Yield Requeue]:
   * identical checks and trace, minus the reentrant monitor.
   *
   * <p>Note [Fused Yield Requeue]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The fused dispatch epilogues ({@link #runFastDispatch}, {@link
   * #runFastDispatchBatch}, {@link #finishFastDispatchSlow}) and the
   * lock-held throwTo/idle legs close their turn inside the SAME
   * {@link RtsLock#LOCK} section that cleared the dispatch marker, so a
   * YIELD requeue there must not re-acquire the already-held monitor.
   * {@link #readyLocked} is the lock-held half of {@link #ready} (See Note
   * [Fused Yield Requeue] at each call site): identical owner, state, and
   * token checks with identical trace lines, minus the monitor. The
   * reentrant acquisition it removes is pure overhead (same thread, same
   * lock); fairness, refusal, and FIFO order are unchanged — the checks,
   * the enqueue, and the trace all run in the same atomic section either
   * way. Callers that do not hold the lock stay on {@link #ready}
   * (INV-RTS-001/002: run-queue mutation is only ever under the lock).
   * Zero benchmark, symbol, or workload names on this path (INV-QUAL-006).
   */
  private boolean readyLocked(Fiber f) {
    Capability c = caps.get(f.capId);
    Thread owner = c.carrier;
    if (owner == null) {
      if (recordTrace) {
        trace.add("ready-refuse-unbound " + f.id);
      }
      return false;
    }
    if (owner != Thread.currentThread()) {
      if (recordTrace) {
        trace.add("ready-refuse-foreign " + f.id);
      }
      return false;
    }
    if (f.state == FiberState.DONE) {
      if (recordTrace) {
        trace.add("ready-refuse-done " + f.id);
      }
      return false;
    }
    if (f.state == FiberState.BLOCKED || f.waitToken != null) {
      if (recordTrace) {
        trace.add("ready-refuse-blocked " + f.id);
      }
      return false;
    }
    if (enqueueLocked(f)) {
      if (recordTrace) {
        trace.add("ready " + f.id);
      }
    }
    return true;
  }

  /**
   * Bind {@link Capability#carrier} for {@code capId} to the current thread for
   * the capability loop (O2T-D1/D2). CAS (not volatile read-then-write): a
   * second live distinct carrier for the same capability is a hard fault.
   * Idempotent when already bound to this thread. Package-visible for tests
   * and harness loops that bind once then step repeatedly.
   */
  void bindCarrier(int capId) {
    if (capId < 0 || capId >= caps.size()) {
      throw new IllegalArgumentException("capId");
    }
    if (capId >= 1) {
      // W13-0: starting capability >= 2 ends single-capability speculation
      // (covers dynamic growth too; idempotent after the first transition).
      RtsSwitchPoints.invalidateSingleCapability();
    }
    // w291-e03: one currentThread capture for the CAS and the Tier-0
    // claim (was two captures per bind; the ring binds per hop).
    Thread self = Thread.currentThread();
    caps.get(capId).casBind(self);
    if (capId == 0 && RtsSwitchPoints.isSingleCapability()) {
      // W13-4: capability 0 starting under the single speculation claims
      // the ByteArray zero-epoch Tier-0 lane for this carrier thread.
      // casBind above throws on contention, so reaching here proves this
      // thread owns capability 0.
      RtsSwitchPoints.registerSingleCarrier(self);
    }
  }

  /**
   * Clear carrier for {@code capId} when the current thread still owns it (end
   * of capability loop / O2T-D2 / OT-2). Package-visible for harness loops —
   * every pool/carrier loop must call this in {@code finally}.
   */
  void unbindCarrier(int capId) {
    if (capId < 0 || capId >= caps.size()) {
      throw new IllegalArgumentException("capId");
    }
    // w291-e03: one currentThread capture for the CAS and the Tier-0
    // release (was two captures per unbind; the ring unbinds per hop).
    Thread self = Thread.currentThread();
    caps.get(capId).casUnbind(self);
    if (capId == 0) {
      // W13-4: leaving capability 0 releases the Tier-0 lane when this
      // thread still holds it (idempotent; a stolen/replaced registration
      // is left alone by thread-identity check).
      RtsSwitchPoints.clearSingleCarrier(self);
    }
  }

  /** Clear carrier if {@code self} still owns it. */
  private void unbindCarrier(Capability c, Thread self) {
    c.casUnbind(self);
    if (c.id == 0) {
      // W13-4: idle-step releases of capability 0 also drop the Tier-0
      // lane; the next bind re-claims it while the speculation holds.
      RtsSwitchPoints.clearSingleCarrier(self);
    }
  }

  /**
   * Release any other capabilities still held by {@code self} (RR move).
   *
   * <p>w290-e04: caps this thread does not currently own are skipped with
   * one opaque carrier read (shared line) instead of a CAS attempt per
   * cap per step ({@link Capability#casUnbind} carries the same guard for
   * its other callers). The sweep runs on every multi-capability
   * {@link #step()} / {@link #stepCapability(int)} call, so on a
   * thread-ring over several capabilities the steady state paid one
   * exclusive carrier-line request per foreign cap per hop; now it pays
   * shared reads only, and the owner's own release still CASes exactly
   * once. Verdict-identical: a cap whose carrier is not {@code self}
   * could not have been cleared by the CAS (See Note [Single-Carrier
   * Opaque Identity Read] in {@link RtsSwitchPoints}; bind/unbind CAS
   * discipline and O2T-D1/D2 ownership are untouched, INV-RTS-001/004).
   */
  private void unbindOtherCaps(Capability keep, Thread self) {
    // w291-e03: indexed sweep (zero Iterator allocation per call; this
    // runs per capability per step on the thread ring, mirroring the
    // W29AN indexed inbox loop in {@link #step}). Same caps, same
    // order, same opaque-guard verdicts as the for-each form.
    for (int i = 0, n = caps.size(); i < n; i++) {
      Capability c = caps.get(i);
      if (c != keep && c.carrierOpaque() == self) {
        c.casUnbind(self);
      }
    }
  }

  /**
   * Bind {@code capId}, run {@code body}, always unbind in {@code finally}
   * (OT-2). Preferred entry for pool/carrier loops so a forgotten unbind
   * cannot leave a live pooled thread as the stuck owner.
   */
  void runCapabilityLoop(int capId, Runnable body) {
    bindCarrier(capId);
    try {
      body.run();
    } finally {
      unbindCarrier(capId);
    }
  }

  /**
   * Ensure {@code f} is not on its capability run queue (park / block path).
   *
   * <p>Wave 29AS fused-handoff invariant: the contended {@code MVar} / {@code
   * TVar} / timer park sections already hold {@link RtsLock#LOCK} across
   * re-check, link, and {@code BLOCKED} publication, so this re-entrant
   * dequeue is the only queue touch on the park path — one lock acquisition
   * per ping-pong hop together with the fused {@link #postHandoffWakeLocked}
   * wake and the chained {@link #tryChainNextLocked} dequeue, all observing
   * the same {@link Capability#runq} as the single source of truth (no
   * hidden handoff slot: {@link #takeNext}, {@link #tryBeginFastDispatch},
   * {@link #serviceIdleAllowUserFfi}, {@link #shutdown}, and the idle
   * deadlock walk all read {@code runq} / the inbox, so a parked fiber is
   * visible to every one of them). The gate uses only live probes ({@link
   * #isFastRuntime}, {@code caps.size}, {@link
   * RtsSwitchPoints#isSingleCapability}), never {@link #fastRuntimeAtInit},
   * so parked fibers behave identically with and without the fast-runtime
   * flags.
   */
  public void block(Fiber f) {
    synchronized (RtsLock.LOCK) {
      if (f.runQueueCap < 0) {
        return;
      }
      if (dequeueLocked(f)) {
        if (recordTrace) {
          trace.add("block " + f.id);
        }
      }
    }
  }

  /**
   * Caller holds {@link RtsLock#LOCK}. The {@link Fiber#runQueueCap} flag
   * makes the common case O(1): a fiber known to be off-queue skips the
   * linear scan. The flag is authoritative for Scheduler-owned mutations,
   * but direct queue surgery (test scaffolding) can leave it stale, so a
   * set flag is confirmed against the recorded queue before refusing —
   * that path heals the flag instead of stranding the fiber.
   */
  private boolean enqueueLocked(Fiber f) {
    // See Note [B3 Direct Handoff Slot]: slot membership is queue
    // membership — an already-stashed fiber is already runnable and must
    // never double-queue (shutdown, throwTo, and idle legs all funnel here).
    if (directHandoff == f) {
      return false;
    }
    if (f.runQueueCap >= 0) {
      if (caps.get(f.runQueueCap).runq.contains(f)) {
        return false;
      }
      f.runQueueCap = -1;
    }
    return enqueueLocked(caps.get(f.capId), f);
  }

  /**
   * Wave 29BD: capability-known enqueue. Identical to {@link
   * #enqueueLocked(Fiber)} when {@code c} is the fiber's capability; hot
   * hand-off callers that already hold it skip the second {@code caps.get}
   * lookup. Caller holds {@link RtsLock#LOCK}.
   */
  private boolean enqueueLocked(Capability c, Fiber f) {
    c.runq.addLast(f);
    f.runQueueCap = c.id;
    signalBoundCarrierLocked(f);
    // Note [Safe adjustor child settlement]: wake propagation for
    // nested callbacks. Signalling only f's own fresh task is
    // insufficient — no loop awaits it, and stopping at the first
    // bound ancestor strands the wake when that ancestor is itself
    // an adjustor child driven inline by an outer carrier loop
    // (outer -> callback A -> callback B: B's timer wake signalled
    // B and A, leaving the outer task asleep). Walk the complete
    // scheduler-owned settle chain (child -> caller -> caller's
    // settle -> ...) and signal EVERY distinct bound task on it,
    // including the outermost task actually awaited by runBoundTask,
    // whose loop then drives the queued nested child inline.
    // Caller holds RtsLock (order RtsLock -> task monitor preserved).
    if (!adjustorSettles.isEmpty() && adjustorSettles.containsKey(f)) {
      java.util.Set<Fiber> seenFibers =
          java.util.Collections.newSetFromMap(new java.util.IdentityHashMap<>());
      java.util.Set<BoundTask> seenTasks =
          java.util.Collections.newSetFromMap(new java.util.IdentityHashMap<>());
      Fiber cur = adjustorSettles.get(f).caller;
      while (cur != null && seenFibers.add(cur)) {
        BoundTask task = boundTasks.get(cur);
        if (task != null && seenTasks.add(task)) {
          task.signalCarrier();
        }
        MallocOps.AdjustorSettle parent = adjustorSettles.get(cur);
        cur = parent == null ? null : parent.caller;
      }
    }
    return true;
  }

  /**
   * Caller holds {@link RtsLock#LOCK}. Clears the flag on removal, and
   * heals a stale flag when the fiber is absent from its recorded queue.
   */
  private boolean dequeueLocked(Fiber f) {
    // See Note [B3 Direct Handoff Slot]: clearing a stashed fiber keeps
    // the slot and the run queue in agreement (park-then-cancel shapes).
    if (directHandoff == f) {
      directHandoff = null;
      return true;
    }
    boolean removed = caps.get(f.capId).runq.remove(f);
    if (removed || f.runQueueCap == f.capId) {
      f.runQueueCap = -1;
    }
    return removed;
  }

  /**
   * Request migration of {@code f} to capability {@code to} (D-015 deferred
   * ownership). Ordered, never coalesced: every accepted call appends one
   * request, and the {@code migrate} trace fires ONLY on commit. A fiber
   * whose current capability is idle commits immediately in the same atomic
   * section as before. A fiber whose current capability holds an owner
   * activity may be mid-dispatch or mid-apply, so the request is appended to
   * that fiber's FIFO and the fiber's cap and queues are returned unchanged;
   * the outermost activity exit settles it in order.
   */
  public void migrate(Fiber f, int to) {
    synchronized (RtsLock.LOCK) {
      // Bound threads never migrate (GHC bound-thread semantics): a
      // migration request for an OS-bound fiber is refused in place --
      // no deferral record, no queue or cap mutation -- so the fiber
      // stays dispatchable only by its attached carrier. Covers both a
      // registered forkOS/main task and a not-yet-registered bound root.
      if (f.osBound) {
        if (recordTrace) {
          trace.add("migrate-refuse-bound " + f.id + " cap=" + to);
        }
        return;
      }
      Capability from = caps.get(f.capId);
      Capability dest = caps.get(to);
      ArrayDeque<Integer> backlog = pendingMigrations.get(f);
      if (backlog != null && !backlog.isEmpty()) {
        // A prior accepted request is still pending: queue behind it even
        // when the current owner is idle. A newer request never commits
        // ahead of older accepted heads.
        backlog.addLast(to);
        if (recordTrace) {
          trace.add("migrate-defer " + f.id + " cap=" + to);
        }
        return;
      }
      if (from.ownerActivityDepth == 0) {
        commitMigrationLocked(f, from, dest, to);
        return;
      }
      // Allocation precedes accepted publication, and publication precedes
      // any observable effect: if the deque or the append throws, no request
      // is recorded and the fiber is untouched (no empty record to clean).
      ArrayDeque<Integer> q = new ArrayDeque<>(4);
      q.addLast(to);
      // Wave 29S: count exactly the new keys (a present key keeps its size).
      if (pendingMigrations.put(f, q) == null) {
        pendingMigrationCount++;
      }
      if (recordTrace) {
        trace.add("migrate-defer " + f.id + " cap=" + to);
      }
    }
  }

  /**
   * Commit one migration (D-015). Caller holds {@link RtsLock#LOCK}. Queued
   * messages move in order BEFORE cap/harness publication, in the same
   * atomic section. Moves at most ONE existing run-queue entry: the fiber
   * re-queues on the destination only when it was actually queued and is
   * still queue-eligible — RUNNING alone never implies enqueue, BLOCKED
   * keeps its blocker/token and stays off-queue, DONE stays off-queue.
   */
  private void commitMigrationLocked(Fiber f, Capability from, Capability dest, int to) {
    // Bound cleanup: a request deferred before the fiber became bound
    // (or registered) must never commit -- drop it without touching
    // queues, inbox, or capId, so no dequeue path can ever observe the
    // bound fiber on a foreign capability.
    if (f.osBound) {
      if (recordTrace) {
        trace.add("migrate-refuse-bound " + f.id + " cap=" + to);
      }
      return;
    }
    // O2-7: drain messages for this fiber from the old inbox to the new head
    // before publishing capId, preserving per-fiber FIFO.
    ArrayDequeDrain.moveFiberMessages(from.inbox, dest.inbox, f);
    boolean wasQueued = from.runq.remove(f);
    if (wasQueued) {
      f.runQueueCap = -1;
    }
    f.capId = to;
    // DO-5 / DN-3: pending/deferred live on Fiber; re-point harness to dest cap.
    f.asyncHarness = dest.async;
    f.scheduler = this;
    if (wasQueued
        && f.blockedOn == null
        && f.state != FiberState.BLOCKED
        && f.state != FiberState.DONE
        && f.runQueueCap < 0) {
      dest.runq.addLast(f);
      f.runQueueCap = to;
    }
    if (recordTrace) {
      trace.add("migrate " + f.id + " cap=" + to);
    }
  }

  /**
   * Open (or same-thread nest into) the owner activity for {@code c} (D-015
   * token API). Pair the token with {@link OwnerActivity#markNormal} and
   * {@link OwnerActivity#close} in a {@code finally}. A thread that is not
   * the current holder cannot enter while another thread holds it.
   */
  OwnerActivity beginOwnerActivity(Capability c) {
    return OwnerActivity.begin(this, c);
  }

  /**
   * Settle deferred migrations on a successful outermost activity exit
   * (D-015). Commits eligible pending heads under {@link RtsLock#LOCK} in
   * per-fiber FIFO order, re-reading each fiber's CURRENT owner per head: a
   * prior commit may have landed the fiber on an active capability, in which
   * case the remaining heads stay deferred there — heads are never
   * bulk-drained from the original source. Emptied queues are removed.
   */
  void settleOwnerActivity(Capability c) {
    synchronized (RtsLock.LOCK) {
      if (pendingMigrationCount == 0) {
        return;
      }
      java.util.Iterator<java.util.Map.Entry<Fiber, ArrayDeque<Integer>>> it =
          pendingMigrations.entrySet().iterator();
      while (it.hasNext()) {
        java.util.Map.Entry<Fiber, ArrayDeque<Integer>> e = it.next();
        Fiber f = e.getKey();
        ArrayDeque<Integer> q = e.getValue();
        for (;;) {
          Integer to = q.peekFirst();
          if (to == null) {
            break;
          }
          int cur = f.capId;
          if (cur < 0 || cur >= caps.size() || to < 0 || to >= caps.size()) {
            if (recordTrace) {
              trace.add("migrate-stall " + f.id);
            }
            break;
          }
          Capability curCap = caps.get(cur);
          if (curCap.ownerActivityDepth > 0) {
            // Landed (or still) on an active capability: defer there.
            break;
          }
          q.pollFirst();
          commitMigrationLocked(f, curCap, caps.get(to), to);
        }
        if (q.isEmpty()) {
          it.remove();
          pendingMigrationCount--;
        }
      }
    }
  }

  /**
   * Abort deferred migrations on a Throwable escape from an outermost owner
   * activity (D-015). Drops ONLY the pending queues whose fiber's CURRENT
   * capId is {@code c}; queues for fibers now owned elsewhere are preserved.
   * The escaping Throwable propagates unchanged; no fiber is readied,
   * cleaned up, or acked here.
   */
  void abortOwnerActivity(Capability c) {
    synchronized (RtsLock.LOCK) {
      if (pendingMigrationCount == 0) {
        return;
      }
      java.util.Iterator<java.util.Map.Entry<Fiber, ArrayDeque<Integer>>> it =
          pendingMigrations.entrySet().iterator();
      while (it.hasNext()) {
        java.util.Map.Entry<Fiber, ArrayDeque<Integer>> e = it.next();
        Fiber f = e.getKey();
        int current = f.capId;
        int fid = f.id;
        if (current == c.id) {
          it.remove();
          pendingMigrationCount--;
          if (recordTrace) {
            trace.add("migrate-abort " + fid);
          }
        }
      }
    }
  }

  /**
   * Cold bad-capability refusal for {@link #postToOwnerLocked} (B3 C2 {@code
   * FreqInlineSize} audit): the string-concat fault construction lives out of
   * line so the hot post path keeps its inline budget. Same text.
   */
  private static IllegalArgumentException faultPostBadCap(int id) {
    return new IllegalArgumentException("postToOwner: bad capId " + id);
  }

  /**
   * Publish {@code message} for the owner of {@code fiber} (WE-3, D-015
   * atomic slice). The capId read, cap validation, {@code caps} lookup,
   * inbox append, and trace all happen in the SAME
   * {@link RtsLock#LOCK} section, so a concurrent migrate cannot
   * interleave between the owner read and the publication.
   */
  @Override
  public void postToOwner(Fiber fiber, Message message) {
    if (fiber == null || message == null) {
      throw new NullPointerException("postToOwner");
    }
    if (message.target() != fiber) {
      throw new IllegalArgumentException("postToOwner: message target mismatch");
    }
    synchronized (RtsLock.LOCK) {
      postToOwnerLocked(fiber, message);
    }
  }

  // See Note [Root wait notification].
  private Thread rootWaiter;

  /**
   * Note [Root wait notification]
   * Only the main drive loop drains capability zero here. Under the
   * same lock as owner publication, either see queued work or register
   * the thread about to park. A post in the gap supplies its park permit
   * before it sleeps. No other carrier ever drains the inbox on its behalf.
   *
   * A notification is only a hint. Retain the timed poll for sources
   * without an inbox post and recheck after timeout or a spurious return.
   * Never hold the RTS lock across a park or leave a carrier registered
   * when this wait returns.
   */
  void parkForRootMessage(long nanos) {
    Thread current = Thread.currentThread();
    synchronized (RtsLock.LOCK) {
      if (!caps.get(0).inbox.isEmpty()) {
        return;
      }
      if (rootWaiter == null) {
        rootWaiter = current;
      }
    }
    try {
      java.util.concurrent.locks.LockSupport.parkNanos(this, nanos);
    } finally {
      synchronized (RtsLock.LOCK) {
        if (rootWaiter == current) {
          rootWaiter = null;
        }
      }
    }
  }

  /**
   * Slot 1 single-section inbox post. Identical to {@link #postToOwner} but
   * the caller already holds {@link RtsLock#LOCK}, so a batch of wakes
   * (STM retry-wake posting, throwTo fan-out) publishes under ONE lock
   * acquisition instead of one per message. The capId read, cap
   * validation, {@code caps} lookup, inbox append, and trace all stay in
   * the caller's section, preserving the WE-3/D-015 atomicity (no migrate
   * can interleave between the owner read and the publication) and the
   * per-fiber FIFO append order of the caller's list. The null/target
   * checks stay on the unlocked {@link #postToOwner} entry; batch callers
   * pass claimed wakes whose target is the fiber by construction.
   */
  void postToOwnerLocked(Fiber fiber, Message message) {
    int id = fiber.capId;
    if (id < 0 || id >= caps.size()) {
      throw faultPostBadCap(id);
    }
    Capability c = caps.get(id);
    c.inbox.addLast(message);
    // See Note [Root wait notification].
    if (id == 0 && rootWaiter != null) {
      Thread waiter = rootWaiter;
      rootWaiter = null;
      java.util.concurrent.locks.LockSupport.unpark(waiter);
    }
    if (recordTrace) {
      trace.add("post " + message.getClass().getSimpleName() + " " + fiber.id);
    }
  }

  /**
   * Post a {@link MessageThrowTo} carrying a prepared, generation-stamped
   * {@link AsyncReq} (clone-failure leg in {@code StackClone}): register
   * the request in {@link #throwToRequests} BEFORE publication — the same
   * order as the foreign throwTo slow leg — so the owner apply resolves
   * the stamp and drops a stale generation dead. A refused post unregisters
   * again, so a failed publication never leaks the identity entry. The
   * caller stamps {@code req.targetGeneration} before calling; this helper
   * adds no locking beyond the map's leaf monitor and {@link #postToOwner}'s
   * established section.
   */
  void postPreparedThrowTo(Fiber target, MessageThrowTo msg, AsyncReq req) {
    throwToRequests.put(msg, req);
    try {
      postToOwner(target, msg);
    } catch (RuntimeException | Error e) {
      throwToRequests.remove(msg);
      throw e;
    }
  }

  /**
   * W35B v2 (Gate-2): single-lock MVar hand-off wake. The Wave 29S v2 direct
   * same-cap owner-carrier bypass and the inbox fallback run inside ONE
   * {@link RtsLock#LOCK} acquisition: when the bypass gate holds, the wake
   * applies directly onto the run queue with zero {@link
   * MessageHandOffComplete} allocation and no inbox / drainAtSafePoint /
   * drainInbox round-trip; otherwise the message is allocated and appended
   * in that SAME lock section — never two acquisitions. Conditions and
   * apply are the 29S v2 block (MVar-parked fiber, sole capability's owning
   * carrier dispatching, empty inbox, no pending migration): no wake is
   * ever applied twice or lost, the empty-inbox gate keeps strict FIFO,
   * and the token ABA check plus {@link #unlinkThrowToWaiter} keep
   * async-scrub semantics. The gate is safety-only (single capability,
   * owning carrier, live dispatch, empty inbox, no migration, BLOCKED with
   * matching token): observability modes never route a safe wake to the
   * fallback — the bypass emits the identical {@code post
   * MessageHandOffComplete} line when {@link #recordTrace} holds, so traced
   * harnesses observe the same event with zero allocation. Gate order is
   * cheapest-first: {@code singleCap} (final field) short-circuits
   * multi-capability wakes before any property read.
   */
  void postHandoffWake(Fiber fiber, Object token) {
    if (fiber == null) {
      throw new NullPointerException("postHandoffWake");
    }
    synchronized (RtsLock.LOCK) {
      postHandoffWakeLocked(fiber, token);
    }
  }

  /**
   * Perf lever 2 (C2 {@code FreqInlineSize} audit): cold bad-capability
   * throw for {@link #postHandoffWakeLocked}. Outlined so the hot hand-off
   * fast path keeps its inline budget; the string-concat fault construction
   * never executes on a well-formed hand-off.
   */
  private static void throwBadHandoffCapId(int id) {
    throw new IllegalArgumentException("postHandoffWake: bad capId " + id);
  }

  /**
   * Perf lever 2: cold inbox-fallback apply for {@link
   * #postHandoffWakeLocked} (the bypass gate declined). Allocates and
   * appends the {@link MessageHandOffComplete} and emits the identical
   * traced post line as the bypass, so the fallback image matches the
   * bypass image exactly. Caller holds {@link RtsLock#LOCK}.
   */
  private void postHandoffWakeFallbackLocked(Capability c, Fiber fiber, Object token) {
    c.inbox.addLast(new MessageHandOffComplete(fiber, token, MVar.HANDOFF_SLOT_ZERO));
    if (recordTrace) {
      trace.add("post " + MessageHandOffComplete.class.getSimpleName() + " " + fiber.id);
    }
  }

  /**
   * Perf lever 2: traced bypass post line for {@link
   * #postHandoffWakeLocked} (emits the identical {@code post} line the
   * inbox fallback emits, so traced harnesses observe the same wake).
   * Outlined so the hot hand-off keeps its inline budget when tracing is
   * armed; in production {@code recordTrace} is a final false and the call
   * site is a single predictable-not-taken branch.
   */
  private void traceHandoffPostLocked(Fiber fiber) {
    trace.add("post " + MessageHandOffComplete.class.getSimpleName() + " " + fiber.id);
  }

  /**
   * Wave 29AK single-cap fused hand-off wake. Identical gate and effects to
   * {@link #postHandoffWake}, but the caller already holds {@link
   * RtsLock#LOCK} (every {@code MVar} slow-path hand-off does: the
   * put/take-into-empty section nests the per-{@code MVar} monitor inside
   * the global lock), so no second acquisition is owed: the
   * put/take hand-off and its wake apply inside ONE lock section instead of
   * two nested reentrant trips. Multi-capability behavior is unchanged: the
   * gate fails on {@code !singleCap} and every effect below runs under
   * the same lock the wrapper would have taken (See Note [Wake-Gate Ground
   * Truth] for the inbox leg).
   *
   * <p>Note [Wake-Gate Ground Truth]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The direct-wake gates below ({@link #postHandoffWakeLocked} and {@link
   * #tryDirectWakeLocked}) test the owner inbox with the exact {@code
   * inbox.isEmpty()} read under {@link RtsLock#LOCK}, never the {@code
   * inboxPending} hint. Every inbox insertion runs through {@link
   * Capability.PendingInbox} (every mutating add raises the hint), so an
   * empty deque is always bypass-safe however the hint reads, and a
   * non-empty deque always takes the message fallback: strict per-fiber
   * FIFO is decided by ground truth, never by the hint. The hint stays the
   * cheap pre-check everywhere a drain may be skipped (fused epilogues,
   * chaining, step gates), where acting on a stale read would strand a
   * message. Timer, async-delivery, throwTo-edge, and capability-affinity
   * legs of the gates are untouched (INV-RTS-001/002/004); the end state
   * (detach, {@code READY}, enqueue, edge settle, trace line, wake
   * attribution) is identical on both legs. Zero benchmark, symbol, or
   * workload names on any of these paths (INV-QUAL-006).
   */
  void postHandoffWakeLocked(Fiber fiber, Object token) {
    int id = fiber.capId;
    if (id < 0 || id >= caps.size()) {
      throwBadHandoffCapId(id);
    }
    Capability c = caps.get(id);
    // W13-fix (P2): the bypass gate is safety-only. The retired
    // {@code !recordTrace} and {@code fastRuntimeAtInit || isFastRuntime()}
    // legs are observability modes, not safety properties: they kept every
    // traced-harness (default, non-fastRuntime) wake on the allocating inbox
    // fallback, so the miniature-dispatcher twins saw a non-empty inbox and
    // an off-queue waiter on the hot path. Tracing is preserved by emitting
    // the identical {@code post MessageHandOffComplete} line on the bypass
    // when {@link #recordTrace} holds (same string as the fallback).
    // See Note [Wake-Gate Ground Truth]: the exact isEmpty read below
    // subsumes the inboxPending hint (every insert raises it), so the hint
    // leg is dropped with a verdict-identical gate and one fewer volatile
    // read per direct wake.
    // w294-e03: cheapest-first gate order. The fiber legs (plain fields on
    // the already-loaded fiber) now run before the
    // {@code isSingleCapability()} speculation probe and the carrier
    // VarHandle leg: every leg is a pure read under this same
    // {@link RtsLock#LOCK} section, so the conjunction verdict is
    // order-independent, while decline shapes (stale token, non-BLOCKED,
    // non-MVar waiter -- every ping-pong miss retry) previously paid the
    // probe before reaching the leg that declines. {@code singleCap}
    // (final) still short-circuits multi-capability wakes first.
    if (singleCap
        && fiber.state == FiberState.BLOCKED
        && fiber.waitToken == token
        && fiber.blockedOn instanceof MVar
        && pendingMigrationCount == 0
        && c.dispatchingFiber != null
        && c.inbox.isEmpty()
        && RtsSwitchPoints.isSingleCapability()
        // Opaque carrier leg (See Note [Single-Carrier Opaque Identity Read]
        // in RtsSwitchPoints): self-equality only, verdict-identical.
        && c.carrierOpaque() == Thread.currentThread()) {
      if (token instanceof WaitEdge edge) {
        // Slot 7D: RtsLock-only MVAR wakes settle with one release store
        // (this method holds RtsLock and the gate above proved a live MVar
        // wait); every other shape keeps the exact CAS.
        if (edge.kind == WaitEdge.Kind.MVAR) {
          edge.awakeUnderLock();
        } else {
          edge.tryAwake();
        }
      }
      Object blocker = fiber.blockedOn;
      fiber.blockedOn = null;
      fiber.waitToken = null;
      fiber.state = FiberState.READY;
      // See Note [B3 Wake-Restore Budget]: the gate above proved blocker
      // is an MVar, for which unlinkThrowToWaiter is a proven no-op (it
      // unlinks only ThrowToBlocker/Fiber registrations). The re-check
      // stays outlined; any other blocker shape still unlinks exactly as
      // before.
      postHandoffWakeUnlinkCold(blocker, fiber);
      // See Note [B3 Direct Handoff Slot]: in the fused regime with
      // nobody queued and nothing stashed, stash instead of the
      // run-queue round-trip (the slot fiber is consumed before the run
      // queue everywhere, so strict FIFO holds); any other shape —
      // including every slow-stepped or traced harness — keeps the
      // exact run-queue tail append as before.
      if (handoffSlotArmed && c.runq.isEmpty() && directHandoff == null) {
        directHandoff = fiber;
        signalBoundCarrierLocked(fiber);
      } else {
        enqueueLocked(c, fiber);
      }
      // ThrowToFairnessWakeAttribution: the bypass applied a real owner wake
      // (BLOCKED fiber requeued with matching token), so attribute it exactly
      // like the inbox fallback's applyWake does below. Structural outcome
      // only (no benchmark, symbol, or workload identity anywhere on this
      // path); without this bump, contended MVar hand-offs that take the
      // zero-allocation bypass stay invisible to ghcjvm.rts.counters while
      // inbox-fallback wakes count, and park/wake pairings never close.
      RtsCounters.bumpWake();
      // The bypass applies the wake with zero allocation, but traced
      // harnesses still observe the identical post line the fallback emits
      // (MVarCheck pins its presence before drain).
      if (recordTrace) {
        traceHandoffPostLocked(fiber);
      }
      return;
    }
    postHandoffWakeFallbackLocked(c, fiber, token);
  }

  /**
   * Cold unlink re-check of {@link #postHandoffWakeLocked} (See Note [B3
   * Wake-Restore Budget]): the hot MVar hand-off never takes this arm (the
   * bypass gate proved an MVar blocker); any other blocker shape unlinks
   * exactly as before. Caller holds {@link RtsLock#LOCK}.
   */
  private void postHandoffWakeUnlinkCold(Object blocker, Fiber fiber) {
    if (blocker instanceof ThrowToBlocker || blocker instanceof Fiber) {
      unlinkThrowToWaiter(blocker, fiber);
    }
  }

  /**
   * Wave 29Z single-cap direct resource wake (timer cancel-before-fire and
   * relatives). Same gate as {@link #postHandoffWake} — sole capability,
   * owning carrier dispatching, empty inbox, no migration, fiber {@code
   * BLOCKED} with matching token on {@code blocker} — but the caller has
   * already settled the wait (edge cancelled, queue removed) and only needs
   * the detach + requeue without a {@link MessageWakeup} allocation or an
   * inbox/drain round-trip. Caller holds {@link RtsLock#LOCK}; effects
   * mirror the owner {@code applyWake} detach exactly (clear, {@code READY},
   * throwTo-edge unlink, enqueue). Returns false when the gate does not hold
   * (caller runs the exact message fallback); never fails closed.
   */
  boolean tryDirectWakeLocked(Fiber fiber, Object token, Blocker blocker) {
    if (fiber == null || token == null || blocker == null) {
      return false;
    }
    if (fiber.scheduler != this) {
      return false;
    }
    int id = fiber.capId;
    if (id < 0 || id >= caps.size()) {
      return false;
    }
    Capability c = caps.get(id);
    // w294-e03: cheapest-first gate order (same shape as
    // {@link #postHandoffWakeLocked}): the plain fiber legs run before the
    // speculation/property probes; every leg is a pure read under
    // {@link RtsLock#LOCK}, so the verdict is order-independent.
    if (!recordTrace
        && singleCap
        && fiber.state == FiberState.BLOCKED
        && fiber.waitToken == token
        && fiber.blockedOn == blocker
        && pendingMigrationCount == 0
        && c.dispatchingFiber != null
        // See Note [Wake-Gate Ground Truth]: exact isEmpty subsumes the hint.
        && c.inbox.isEmpty()
        && RtsSwitchPoints.isSingleCapability()
        && (fastRuntimeAtInit || isFastRuntime())
        // Opaque carrier leg (See Note [Single-Carrier Opaque Identity Read]
        // in RtsSwitchPoints): self-equality only, verdict-identical.
        && c.carrierOpaque() == Thread.currentThread()) {
      Object b = fiber.blockedOn;
      fiber.blockedOn = null;
      fiber.waitToken = null;
      fiber.state = FiberState.READY;
      unlinkThrowToWaiter(b, fiber);
      enqueueLocked(c, fiber);
      // ThrowToFairnessWakeAttribution: same real owner wake as the bypass
      // above and the inbox fallback below — attribute it so direct resource
      // wakes close the park/wake pairing under ghcjvm.rts.counters=true.
      RtsCounters.bumpWake();
      return true;
    }
    return false;
  }

  /**
   * Apply one inbox message on {@code self}, or forward when {@code target.capId}
   * no longer names {@code self} (WE-3 migrate rule). Forward appends at the
   * tail so successive forwards preserve per-fiber FIFO (Addition B.1 / O2R-6).
   */
  void applyInboxMessage(Capability self, Message msg) {
    // D-015: direct application is protected too — nested-share when the
    // drain loop already holds the activity, own scope otherwise.
    OwnerActivity act = beginOwnerActivity(self);
    boolean normal = false;
    try {
      Fiber target = msg.target();
      boolean stale;
      StackClone.CloneRequest droppedClone = null;
      synchronized (RtsLock.LOCK) {
        // Stale-forward decision with no cached destination: the owner
        // re-read, range validation, caps lookup, inbox append, and trace
        // all happen in this SAME lock section.
        int current = target.capId;
        if (current != self.id) {
          if (current < 0 || current >= caps.size()) {
            if (recordTrace) {
              trace.add("forward-drop bad-cap " + target.id);
            }
            // Terminal drop (handled after this lock section): a clone
            // request carried by this message will never be delivered, so
            // its send-leg pin must be released and its requester failed
            // rather than stranded; a dropped throwTo's prepared entry
            // is unregistered so the identity map cannot leak it.
            if (msg instanceof MessageWakeup w
                && w.token() instanceof StackClone.CloneRequest request) {
              droppedClone = request;
            } else if (msg instanceof MessageThrowTo th) {
              throwToRequests.remove(th);
            }
          } else {
            Capability dest = caps.get(current);
            dest.inbox.addLast(msg);
            if (recordTrace) {
              trace.add(
                  "forward " + msg.getClass().getSimpleName() + " " + target.id + " → " + dest.id);
            }
          }
          stale = true;
        } else {
          stale = false;
        }
      }
      if (droppedClone != null) {
        // Outside RtsLock.LOCK: release the dropped clone's pin exactly
        // once and raise its captured requester (generation-stamped).
        StackClone.dropCloneRequest(
            target,
            droppedClone,
            "REFUSED: stg_sendCloneStackMessagezh clone forward-drop bad-cap");
      }
      if (!stale) {
        switch (msg) {
          // Snapshot only on the owning capability, after the migration
          // check above. This request never consumes the target's wait.
          case MessageWakeup w when w.token() instanceof StackClone.CloneRequest request ->
              applyCloneStackMessage(target, request);
          case MessageWakeup w -> applyWake(w.target(), w.token(), "wakeup");
          case MessageHandOffComplete h -> applyWake(h.target(), h.token(), "handoff");
          case MessageBlackHoleWake b -> applyWake(b.target(), b.token(), "bh-wake");
          case MessageThrowTo th -> applyThrowToMessage(th);
          case MessageBlockedIndefinitely bi -> applyBlockedIndefinitely(bi);
          case MessageFdComplete fc -> applyFdComplete(fc);
          case MessageFdReadyComplete fr -> applyFdReadyComplete(fr);
          case MessageSafeIoComplete sc -> applySafeIoComplete(sc);
          case MessageShutdown sh -> applyShutdownMessage(sh);
        }
      }
      normal = true;
    } finally {
      if (normal) {
        act.markNormal();
      }
      act.close();
    }
  }

  /**
   * Owner-side other-thread stack clone ({@code stg_sendCloneStackMessagezh}):
   * clone {@code target}'s explicit stack on this owning carrier at the
   * current semantic safe point and publish the snapshot into the request's
   * MVar ({@link StackClone#deliverClone}). The target is never woken,
   * parked, or resumed by this apply; its stack is read-only here.
   */
  private void applyCloneStackMessage(Fiber target, StackClone.CloneRequest req) {
    StackClone.deliverClone(target, req);
    if (recordTrace) {
      synchronized (RtsLock.LOCK) {
        trace.add("clone-stack " + target.id);
      }
    }
  }

  /**
   * Owner-side unpark (F7D-1 / Decision 1/5): wake of a fiber that is not
   * {@link FiberState#BLOCKED} with a matching token is a pure no-op. Stale
   * token is refused and counted. Unlink runs under the lock before READY.
   */
  private void applyWake(Fiber fiber, Object token, String kind) {
    synchronized (RtsLock.LOCK) {
      if (fiber.state == FiberState.DONE) {
        applyWakeDoneLocked(fiber, token, kind);
        return;
      }
      if (fiber.state != FiberState.BLOCKED) {
        // Decision 1: not BLOCKED → no-op (no credits).
        if (recordTrace) {
          trace.add(kind + "-noop " + fiber.id + " state=" + fiber.state);
        }
        return;
      }
      if (fiber.waitToken == null || fiber.waitToken != token) {
        staleWakeRefused++;
        if (recordTrace) {
          trace.add(kind + "-stale " + fiber.id);
        }
        return;
      }
      Object blocker = fiber.blockedOn;
      if (blocker instanceof Blocker b) {
        b.cancel(fiber, token);
      }
      if (token instanceof WaitEdge edge) {
        edge.tryAwake();
      }
      fiber.blockedOn = null;
      fiber.waitToken = null;
      fiber.state = FiberState.READY;
      // The wait ended: drop the (target, fiber) wait-index edge, if any.
      unlinkThrowToWaiter(blocker, fiber);
      enqueueLocked(fiber);
      // Post-G/H phase attribution: the BLOCKED fiber was woken and queued.
      RtsCounters.bumpWake();
      if (blocker instanceof Blocker b2) {
        b2.afterWake(fiber, token);
      }
      if (recordTrace) {
        trace.add(kind + " " + fiber.id);
      }
    }
  }

  /**
   * Wave 29AX outlined DONE arm of {@link #applyWake} (a completion for an
   * already-dead fiber). Caller holds {@link RtsLock#LOCK}; the D-126 lane
   * unlink runs under the same section, never touching fiber state.
   */
  private void applyWakeDoneLocked(Fiber fiber, Object token, String kind) {
    if (recordTrace) {
      trace.add(kind + "-refuse-done " + fiber.id);
    }
    // D-126: a completion for an already-dead fiber still unlinks its
    // lane waiter (exact token), so the lane keeps no waiter for a
    // DONE fiber. Lane afterWake implementations only drop the exact
    // (fiber, token) waiter and never touch fiber state.
    Object doneBlocker = fiber.blockedOn;
    if (doneBlocker instanceof Blocker b && token != null) {
      b.afterWake(fiber, token);
    }
  }

  /** Per-owner harness for {@code fiber}'s capability (DN-3). */
  AsyncHarness harnessOf(Fiber fiber) {
    if (fiber.asyncHarness != null) {
      return fiber.asyncHarness;
    }
    return caps.get(fiber.capId).async;
  }

  private void applyThrowToMessage(MessageThrowTo msg) {
    Fiber target = msg.target();
    Fiber sender = msg.sender();
    // Generation proof + enqueue are ONE RtsLock section (See Note [ThreadId
    // Lifetime Retirement] in ThreadId): map removal (TD-8), the DONE check,
    // timeout resolution, the AsyncReq generation-stamp check, and the
    // enqueue/deliver decision all commit atomically against retirement and
    // checkout, which take the same lock — so a posted message can never slip
    // between removal and enqueue into a recycled replacement generation.
    // Sender-cancelled requests still lose to REVOKED below inside the same
    // section; dropped messages release the sender after the section with
    // the pinned dead/timeout-consumed acknowledgement.
    String dropAck = null;
    synchronized (RtsLock.LOCK) {
      AsyncReq prepared = throwToRequests.remove(msg);
      TimeoutOps.TimeoutEntry te = null;
      if (target.state == FiberState.DONE || target.faultMessage() != null) {
        dropAck = "dead";
      } else {
        // Wave 29AZ: timeout fires prepared their request at fire time (the timer
        // sender never parks, so no throwToRequests slot exists). A consumed entry
        // (normal completion won the race after the fire) drops the message with
        // the dead-ack release; otherwise the prepared request rides the exact
        // path below (revoke still wins at every delivery check).
        if (prepared == null) {
          te = TimeoutOps.entryForMessage(msg);
          if (te != null) {
            if (te.consumed) {
              dropAck = "timeout-consumed";
            } else {
              prepared = te.req;
            }
          }
        }
        // Exactly-once enqueue (W1.6): foreign throwTo must not pre-mutate pending;
        // owner always enqueues here. Prefer the AsyncReq prepared at throwTo time
        // (revoke may have won before apply); fall back to sender's current blocker.
        if (dropAck == null && prepared == null
            && sender.blockedOn instanceof ThrowToBlocker tb
            && tb.message() == msg) {
          prepared = tb.request();
        }
        ThreadId proof = prepared != null ? prepared.targetGeneration : null;
        if (proof == null && te != null) {
          proof = te.targetHolder;
        }
        if (dropAck == null && proof != null && target.threadId != proof) {
          // Stale generation: the shell has been recycled since this message
          // was stamped. Never deliver into the replacement; dead-ack below.
          dropAck = "dead";
        }
        if (dropAck == null) {
          AsyncHarness h = harnessOf(target);
          // Enqueue, dispatch-marker check, and the delivery/ready decision are
          // in this same RtsLock section: marker claims also take this lock, so the
          // carrier cannot claim the target between the check and tryDeliver
          // and have its running stack unwound from this thread. Pending
          // mutation inside enqueuePrepared serializes on the same lock
          // (Fiber.enqueueAsync; reentrant here). Lock order stays
          // RtsLock -> BoundTask monitor / harness bookkeeping.
          if (prepared != null) {
            if (prepared.state() == AsyncReq.State.REVOKED) {
              if (recordTrace) {
                trace.add("throwto-msg-revoked " + sender.id + " → " + target.id);
              }
              return;
            }
            h.enqueuePrepared(target, prepared);
          } else {
            h.throwTo(target, msg.exception(), "postToOwner", sender);
          }
          // Only the carrier may unwind a bound stack while it is running.
          if (target.osBound && isDispatchingFiber(target)) return;
          if (target.raised != null) {
            // Already raised by a foreign sync path — owner only enqueues.
            // D-014: never requeue the fiber that is currently dispatching;
            // its wakeup is the dispatch itself. Pending enqueue, raise
            // commit, and sender ack proceed untouched.
            if (isDispatchingFiber(target)) {
              if (recordTrace) {
                trace.add("throwto-msg-skip-ready-dispatching " + target.id);
              }
            } else if (!ready(target)) {
              if (recordTrace) {
                trace.add("ready-refuse-after-throwto-msg " + target.id);
              }
            }
          } else if (AsyncHarness.deliverable(target)) {
            boolean wasBlocked = target.blockedOn != null;
            int st = h.tryDeliver(target, "throwto-msg");
            if (st == Abi.RAISE && (wasBlocked || target.blockedOn == null)) {
              // Raise-site release is inside tryDeliver / applyCancelResult (TD-1).
              // D-014: same dispatching-fiber guard as above; no
              // reject-all-RUNNING — queued fibers and YIELD need that state.
              if (isDispatchingFiber(target)) {
                if (recordTrace) {
                  trace.add("throwto-msg-skip-ready-dispatching " + target.id);
                }
              } else if (!ready(target)) {
                if (recordTrace) {
                  trace.add("ready-refuse-after-throwto-msg " + target.id);
                }
              }
            }
            // Wave 19 Track 4: tryDeliver may have committed a raise on the target;
            // refresh its poll word (no-op when the target is queued for dispatch,
            // which re-syncs at mount).
            target.refreshPollFlags();
          }
          if (recordTrace) {
            trace.add("throwto-msg " + sender.id + " → " + target.id);
          }
        }
      }
    }
    if (dropAck != null) {
      releaseThrowToSender(sender, target, dropAck, msg);
    }
  }

  private void applyBlockedIndefinitely(MessageBlockedIndefinitely msg) {
    Fiber target = msg.target();
    Object msgToken = msg.token();
    synchronized (RtsLock.LOCK) {
      if (target.state == FiberState.DONE) {
        if (recordTrace) {
          trace.add("blocked-indef-refuse-done " + target.id);
        }
        return;
      }
      if (msgToken != null) {
        // Exact-token close: a stale or superseded wait refuses without
        // effect, so a late close can never clear or inject a later wait.
        // A null token keeps the legacy unconditional path (generic
        // compatibility for producers that predate token tracking).
        if (target.state != FiberState.BLOCKED) {
          if (recordTrace) {
            trace.add("close-noop " + target.id + " state=" + target.state);
          }
          return;
        }
        if (target.waitToken == null || target.waitToken != msgToken) {
          staleWakeRefused++;
          if (recordTrace) {
            trace.add("close-stale " + target.id);
          }
          return;
        }
      }
      Object blocker = target.blockedOn;
      Object token = target.waitToken;
      if (blocker instanceof Blocker b && token != null) {
        b.cancel(target, token);
      }
      if (target.state == FiberState.BLOCKED) {
        target.blockedOn = null;
        target.waitToken = null;
        target.state = FiberState.READY;
        unlinkThrowToWaiter(blocker, target);
      }
      target.enqueueAsync(new AsyncReq(0L, msg.exception(), "blocked-indefinitely", null));
      enqueueLocked(target);
      if (msgToken != null && blocker instanceof Blocker b2 && token != null) {
        // Exact-token close: owner-completion cleanup reuses the existing
        // afterWake hook (mirrors applyWake; shutdown already does this).
        // Lets a lane return LOST+retain for late-async cancel while the
        // owner close still unlinks exactly. Null-token path unchanged.
        b2.afterWake(target, token);
      }
      if (recordTrace) {
        trace.add("blocked-indef " + target.id);
      }
    }
  }

  /**
   * Owner-side fdReady-safe tri-state completion (Goal 0024
   * fdReady row). Same token discipline as {@link #applyFdComplete}
   * (DONE refuses, non-BLOCKED no-ops, stale token is refused and
   * counted). Delivers the C result into {@code w[0]} and records
   * errno into the target's device cell on -1 only (timeout and
   * ready leave errno untouched, exactly like C).
   */
  private void applyFdReadyComplete(MessageFdReadyComplete msg) {
    Fiber target = msg.target();
    Object token = msg.token();
    synchronized (RtsLock.LOCK) {
      if (target.state == FiberState.DONE) {
        if (recordTrace) {
          trace.add("fdready-refuse-done " + target.id);
        }
        return;
      }
      if (target.state != FiberState.BLOCKED) {
        if (recordTrace) {
          trace.add("fdready-noop " + target.id + " state=" + target.state);
        }
        return;
      }
      if (target.waitToken == null || target.waitToken != token) {
        staleWakeRefused++;
        if (recordTrace) {
          trace.add("fdready-stale " + target.id);
        }
        return;
      }
      Object blocker = target.blockedOn;
      if (blocker instanceof Blocker b) {
        b.cancel(target, token);
      }
      if (token instanceof WaitEdge edge) {
        edge.tryAwake();
      }
      target.blockedOn = null;
      target.waitToken = null;
      unlinkThrowToWaiter(blocker, target);
      // W14-2 WE-2: the target is parked (unmounted); the C result lands in
      // its parked word slot under RtsLock.LOCK and the dispatch mount
      // restores it to w[0].
      target.writeHandoffWord0(msg.result());
      if (msg.result() < 0) {
        target.deviceErrno = msg.errno();
      }
      target.state = FiberState.READY;
      enqueueLocked(target);
      if (blocker instanceof Blocker b2) {
        b2.afterWake(target, token);
      }
      if (recordTrace) {
        trace.add("fdready-" + msg.result() + " " + target.id);
      }
    }
  }

  /**
   * Owner-side fd-wait completion (Goal 0024 fd-wait row). Mirrors
   * {@link #applyWake} token discipline (DONE refuses, non-BLOCKED
   * no-ops, stale token is refused and counted). {@code READY}
   * requeues plainly. {@code BAD_FD} requeues with the synchronous
   * {@code awaitEvent} IOError in {@code raised} and {@link
   * RaiseResume} in {@code next}, so the dispatcher unwinds at the
   * resume point regardless of mask — the native primop outcome,
   * not an async request. {@code FAILED} requeues with worker-set
   * fault text ({@code runOne} diverts to DONE); a null text from
   * a legacy producer faults loudly with a fixed marker. {@code CLOSED}
   * requeues with an async {@code RESOURCE_CLOSED} raise (NioWait
   * close shape).
   */
  private void applyFdComplete(MessageFdComplete msg) {
    Fiber target = msg.target();
    Object token = msg.token();
    synchronized (RtsLock.LOCK) {
      if (target.state == FiberState.DONE) {
        if (recordTrace) {
          trace.add("fd-refuse-done " + target.id);
        }
        return;
      }
      if (target.state != FiberState.BLOCKED) {
        if (recordTrace) {
          trace.add("fd-noop " + target.id + " state=" + target.state);
        }
        return;
      }
      if (target.waitToken == null || target.waitToken != token) {
        staleWakeRefused++;
        if (recordTrace) {
          trace.add("fd-stale " + target.id);
        }
        return;
      }
      Object blocker = target.blockedOn;
      if (blocker instanceof Blocker b) {
        b.cancel(target, token);
      }
      if (token instanceof WaitEdge edge) {
        edge.tryAwake();
      }
      target.blockedOn = null;
      target.waitToken = null;
      unlinkThrowToWaiter(blocker, target);
      switch (msg.outcome()) {
        case READY -> {}
        case BAD_FD -> {
          target.raised =
              new HsException(HsException.USER, RtsExceptions.awaitEventBadFd());
          // Slice 4: fd-error raise site on the target, same gate as Fiber.raise.
          CostCentreStack.stampRaiseSite(target, target.raised);
          target.next = RaiseResume.frame();
          // The sync raise is committed: skip ONE async poll so a
          // pending throwTo cannot fault "overwrite committed raise"
          // before RaiseResume runs (CatchFrame precedent). The
          // pending async stays queued for the next safe point.
          target.skipAsyncPoll = true;
        }
        case FAILED -> {
          String text = msg.failureText();
          if (text == null) {
            text = "FdWaitOps: FAILED completion without failure text (legacy producer)";
          }
          target.fault(text);
        }
        case CLOSED ->
            target.enqueueAsync(new AsyncReq(0L,
                new HsException(HsException.RESOURCE_CLOSED, null), "fdwait-closed", null));
      }
      // Wave 19 Track 4: BAD_FD arms the skip leg above; refresh the word
      // (queued fibers re-sync at mount, so this is promptness hygiene).
      target.refreshPollFlags();
      target.state = FiberState.READY;
      enqueueLocked(target);
      if (blocker instanceof Blocker b2) {
        b2.afterWake(target, token);
      }
      if (recordTrace) {
        trace.add("fd-" + msg.outcome().name().toLowerCase() + " " + target.id);
      }
    }
  }

  /**
   * Owner-side safe read/write completion (Goal 0028 safe-io row). Same
   * token discipline as {@link #applyFdReadyComplete} (DONE refuses,
   * non-BLOCKED no-ops, stale token is refused and counted). A non-null
   * {@code failureText} is a worker-internal failure and faults the fiber
   * loudly (the fd FAILED mirror; {@code runOne} diverts to DONE),
   * ignoring result/errno. Otherwise the C result lands in {@code w[0]}
   * and errno lands in the target's device cell if and only if the
   * result is -1 (success preserves the cell, exactly like C).
   */
  private void applySafeIoComplete(MessageSafeIoComplete msg) {
    Fiber target = msg.target();
    Object token = msg.token();
    synchronized (RtsLock.LOCK) {
      if (target.state == FiberState.DONE) {
        if (recordTrace) {
          trace.add("safeio-refuse-done " + target.id);
        }
        return;
      }
      if (target.state != FiberState.BLOCKED) {
        if (recordTrace) {
          trace.add("safeio-noop " + target.id + " state=" + target.state);
        }
        return;
      }
      if (target.waitToken == null || target.waitToken != token) {
        staleWakeRefused++;
        if (recordTrace) {
          trace.add("safeio-stale " + target.id);
        }
        return;
      }
      Object blocker = target.blockedOn;
      if (blocker instanceof Blocker b) {
        b.cancel(target, token);
      }
      if (token instanceof WaitEdge edge) {
        edge.tryAwake();
      }
      target.blockedOn = null;
      target.waitToken = null;
      unlinkThrowToWaiter(blocker, target);
      String failure = msg.failureText();
      if (failure != null) {
        target.fault(failure);
      } else {
        // W14-2 WE-2: parked (unmounted) target; see applyFdReadyComplete.
        target.writeHandoffWord0(msg.result());
        if (msg.result() < 0) {
          target.deviceErrno = msg.errno();
        }
      }
      target.state = FiberState.READY;
      enqueueLocked(target);
      if (failure == null) {
        // See Note [Safe I/O completion and the running fiber].
        boundTurnForSafeIoWakeLocked(target);
      }
      if (blocker instanceof Blocker b2) {
        b2.afterWake(target, token);
      }
      if (recordTrace) {
        trace.add("safeio-" + (failure != null ? "failed" : msg.result()) + " " + target.id);
      }
    }
  }

  /**
   * Note [Safe I/O completion and the running fiber]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Draining an inbox makes a waiter runnable, but a CPU-bound peer
   * can still spend an entire quantum before giving it a turn. After
   * validating the wait token and enqueueing the waiter, let the owner
   * expire the peer's fuel. Dispatcher will yield on the usual explicit
   * stack boundary. This neither transfers control here nor delivers an
   * asynchronous exception. Never write another carrier's plain fuel
   * field, or interfere with a bound or nested dispatch protocol.
   * Called with RtsLock.LOCK held.
   */
  private void boundTurnForSafeIoWakeLocked(Fiber woken) {
    int capId = woken.capId;
    if (capId < 0 || capId >= caps.size()) {
      return;
    }
    Capability c = caps.get(capId);
    if (c.carrier != Thread.currentThread()) {
      return;
    }
    Fiber running = c.dispatchingFiber;
    if (running == null || running == woken) {
      return;
    }
    if (running.scheduler != this
        || running.capId != capId
        || running.state != FiberState.RUNNING
        || running.osBound
        || !running.yieldToScheduler) {
      return;
    }
    if (running.fuel > 0) {
      running.fuel = 0;
    }
  }

  private void applyShutdownMessage(MessageShutdown msg) {
    Fiber target = msg.target();
    synchronized (RtsLock.LOCK) {
      Object wokenBlocker = null;
      Object wokenToken = null;
      if (target.state == FiberState.BLOCKED) {
        Object blocker = target.blockedOn;
        Object token = target.waitToken;
        if (blocker instanceof Blocker b && token != null) {
          b.cancel(target, token);
        }
        target.blockedOn = null;
        target.waitToken = null;
        target.state = FiberState.READY;
        unlinkThrowToWaiter(blocker, target);
        wokenBlocker = blocker;
        wokenToken = token;
      }
      if (target.state != FiberState.DONE) {
        enqueueLocked(target);
      }
      // Shutdown-path unlink: nonmutating lanes (SAFE strerror) keep
      // the waiter in cancel, and the later completion handoff noops
      // on the READY fiber — so detach the exact (fiber, token)
      // waiter here, mirroring applyWake. The fiber is detached from
      // this wait either way, so a live waiter would orphan exactly
      // like a settled one. No-op for cancel-unlinking lanes.
      if (wokenBlocker instanceof Blocker b2 && wokenToken != null) {
        b2.afterWake(target, wokenToken);
      }
      if (recordTrace) {
        trace.add("shutdown-msg " + target.id);
      }
    }
  }

  /**
   * Release a throwTo sender at raise or target death (design §5). Wake only via
   * {@link #postToOwner}{@link MessageWakeup} when the caller is not the sender's
   * owner; the sender's owner applies the wake directly (same semantics as
   * draining that message).
   */
  void releaseThrowToSender(Fiber sender, Fiber target, String ack) {
    releaseThrowToSender(sender, target, ack, null);
  }

  // An obsolete post can arrive after the sender has blocked on a new
  // throw to the same recycled shell. Check the exact post under the
  // same lock that selects its wake token, including the tokenless path.
  private void releaseThrowToSender(
      Fiber sender, Fiber target, String ack, MessageThrowTo expected) {
    // D-081: a cross-scheduler ack must wake the sender on its own
    // scheduler: posting to this scheduler's caps would publish the wakeup
    // on the target scheduler (or throw when sender.capId is out of range
    // here). Dispatch once; the recursive call sees scheduler == this and
    // runs the owner path below.
    if (sender.scheduler != null && sender.scheduler != this) {
      sender.scheduler.releaseThrowToSender(sender, target, ack, expected);
      return;
    }
    // Wave 29W: fast skip when there is nothing to release. On a single-cap
    // scheduler where this thread is the sole carrier, a same-scheduler
    // RUNNING sender's blockedOn cannot race: null -> non-null transitions
    // are self-parks on the fiber's own running thread (this thread, which
    // is not parking right now), so an observed null is stable and the
    // slow path below would only add the trace line.
    if (sender.scheduler == this
        && sender.blockedOn == null
        && singleCap
        && caps.get(0).carrier == Thread.currentThread()) {
      if (recordTrace) {
        synchronized (RtsLock.LOCK) {
          trace.add("throwto-ack " + sender.id + " " + ack);
        }
      }
      return;
    }
    Object token = null;
    boolean throwToBlocker = false;
    synchronized (RtsLock.LOCK) {
      if (sender.blockedOn instanceof ThrowToBlocker tb && tb.target() == target
          && (expected == null || tb.message() == expected)) {
        token = sender.waitToken;
        throwToBlocker = true;
      } else if (expected == null && sender.blockedOn == target) {
        // Legacy harness that still pins blockedOn to the target Fiber.
        unlinkThrowToWaiter(sender.blockedOn, sender);
        sender.blockedOn = null;
        if (sender.state == FiberState.BLOCKED) {
          sender.state = FiberState.READY;
        }
        if (sender.state != FiberState.DONE) {
          enqueueLocked(sender);
        }
        if (recordTrace) {
          trace.add("throwto-ack " + sender.id + " " + ack);
        }
        return;
      }
    }
    if (throwToBlocker && token != null) {
      Capability sc = caps.get(sender.capId);
      boolean onSenderOwner =
          sc.carrier != null && sc.carrier == Thread.currentThread();
      if (onSenderOwner) {
        applyWake(sender, token, "throwto-wake");
      } else {
        postToOwner(sender, new MessageWakeup(sender, token));
      }
    } else if (throwToBlocker) {
      synchronized (RtsLock.LOCK) {
        if (sender.blockedOn instanceof ThrowToBlocker tb && tb.target() == target
            && (expected == null || tb.message() == expected)) {
          unlinkThrowToWaiter(sender.blockedOn, sender);
          sender.blockedOn = null;
          sender.waitToken = null;
          if (sender.state == FiberState.BLOCKED) {
            sender.state = FiberState.READY;
          }
          if (sender.state != FiberState.DONE) {
            enqueueLocked(sender);
          }
        }
      }
    }
    if (recordTrace) {
      synchronized (RtsLock.LOCK) {
        trace.add("throwto-ack " + sender.id + " " + ack);
      }
    }
  }


  /** Poll attached timer/NIO completion ingress without dispatching fibers. */
  public void pollIngress() {
    signalIngress.pollIngress();
    if (timers != null) {
      timers.fireDue();
    }
    // Wave 29AZ: armed System.Timeout entries fire on the same ingress.
    TimeoutOps.fireDue(timeoutQueue);
    if (nio != null) {
      try {
        nio.poll();
      } catch (java.io.IOException ignored) {
        // Closed/cancelled selector: treat as no events.
      }
    }
  }

  /**
   * Drain only {@code c}'s inbox (owner-only; O2-10). Package-visible for
   * mutation probes, the harness seam driver, and the owner-step phase
   * sequence (task item 8).
   */
  void drainOwnerInbox(Capability c) {
    c.drainInbox();
  }

  /**
   * Owner-step phase: take the next runnable fiber on {@code c} under
   * {@link RtsLock#LOCK}, or null when the run queue is empty.
   */
  Fiber takeNext(Capability c) {
    synchronized (RtsLock.LOCK) {
      // See Note [B3 Handoff Visibility]: the stashed fiber counts as
      // queued and is consumed first (it was logically enqueued first).
      // Bound-carrier affinity: an ineligible stash (a bound fiber whose
      // carrier is another thread) is NOT consumed -- it stays stashed
      // for its own carrier and the queue search below runs instead.
      Fiber h = directHandoff;
      if (h != null && eligibleOnCurrentCarrierLocked(h)) {
        directHandoff = null;
        h.runQueueCap = -1;
        return h;
      }
      // Fast common case: queue head eligible (the overwhelmingly common
      // shape -- no bound work queued ahead of unbound work).
      Fiber head = c.runq.peekFirst();
      if (head != null && eligibleOnCurrentCarrierLocked(head)) {
        c.runq.pollFirst();
        head.runQueueCap = -1;
        return head;
      }
      // Skip ineligible entries in place (bound fibers awaiting their own
      // carrier): first eligible fiber in dispatch order wins; ineligible
      // entries keep their queue positions and are never dropped here.
      // Null means no eligible work on this carrier (empty, or bound-only
      // work queued for another carrier -- never report it taken).
      for (java.util.Iterator<Fiber> it = c.runq.iterator(); it.hasNext(); ) {
        Fiber f = it.next();
        if (eligibleOnCurrentCarrierLocked(f)) {
          it.remove();
          f.runQueueCap = -1;
          return f;
        }
      }
      return null;
    }
  }

  /**
   * Owner-step phase: STM resume arm. Returns null when the fiber should
   * continue to {@link #runOne}; otherwise the scheduler status already
   * handled (caller must return true from step).
   */
  StmTxn.Outcome resumeStm(Fiber f) {
    return Stm.resumeIfPending(f);
  }

  /**
   * M1 hook: take and clear weak-death delivery records (see
   * {@link #pendingWeakDeaths}). Deaths are delivered by spawned
   * finalizer fibers, never retained here, so this is empty in
   * normal service (non-empty only when a caller explicitly stages
   * records). Takes {@link RtsLock#LOCK}. Never null.
   */
  List<WeakTrace.Death> drainWeakDeaths() {
    synchronized (RtsLock.LOCK) {
      if (pendingWeakDeaths.isEmpty()) {
        return List.of();
      }
      List<WeakTrace.Death> out = new ArrayList<>(pendingWeakDeaths);
      pendingWeakDeaths.clear();
      return out;
    }
  }

  /**
   * w275-s3b: synchronously step spawned weak-finalizer fibers on
   * capability 0 until none can run, a finalizer BLOCKS for real work, or
   * the bounded step budget ({@link WeakFamily#MAX_DRAIN_STEPS}) is spent.
   * Called at every GC safe point that spawns finalizers (YIELD/BLOCK
   * boundary service, idle census) and from {@link #shutdown}, so finalizers
   * claimed by a {@code performGC} pass run before {@code performGC}
   * returns to Haskell code, and no queued finalizer fiber is silently
   * dropped at shutdown. Reentrancy: a finalizer that itself yields at a
   * {@code performGC} boundary reaches this method while an outer drain is
   * live; the nested call returns at once and the outer loop picks the
   * newly spawned fibers up from {@link #weakFamily} in spawn order.
   * Refuses (leaving fibers queued, never stranding them dequeued) when
   * capability 0 already has a live dispatch record. Caller holds no
   * {@link RtsLock#LOCK} (the poll/dequeue sections take it briefly; each
   * {@link #runOne} runs unlocked, exactly like an ordinary owner step).
   *
   * @return the number of finalizer dispatches issued by this drain
   */
  int drainFinalizerFibers() {
    if (caps.isEmpty() || !weakFamily.beginDrain()) {
      return 0;
    }
    Capability c = caps.get(0);
    int steps = 0;
    try {
      int budget = WeakFamily.MAX_DRAIN_STEPS;
      while (budget-- > 0) {
        Fiber fin;
        synchronized (RtsLock.LOCK) {
          if (c.dispatchingFiber != null) {
            return steps;
          }
          fin = weakFamily.pollRunnable();
          if (fin == null) {
            return steps;
          }
          dequeueLocked(fin);
        }
        runOne(c, fin);
        steps++;
        if (fin.state == FiberState.DONE) {
          weakFamily.forget(fin);
        } else {
          // w275-s3b: a fin that BLOCKed is off-queue (its BLOCK is its
          // park, whether the state was set by park or by a bare BLOCK
          // return); never re-step it in this drain. A fin that YIELDED
          // was requeued by runOne and continues in the loop.
          synchronized (RtsLock.LOCK) {
            if (fin.runQueueCap < 0 && directHandoff != fin) {
              weakFamily.skipThisDrain(fin);
            }
          }
        }
      }
      return steps;
    } finally {
      weakFamily.endDrain();
    }
  }

  /**
   * w275-s3b shutdown finalizer settlement, run before any fiber is
   * marked DONE: staged death records and one forced owed pass (C
   * finalizers run synchronously inside the pass; Haskell actions spawn
   * finalizer fibers) are spawned on capability 0, then every spawned
   * finalizer fiber is drained synchronously and boundedly while this
   * thread owns capability 0. Honest limits (INV-HEAP-003): the forced
   * pass runs only on a single-capability scheduler (no multi-cap
   * stopped-world handshake exists; already-spawned finalizers still
   * drain when this thread is the capability-0 carrier), and a finalizer
   * that BLOCKs stays queued and is settled DONE by the shutdown sweep
   * below without completion. When capability 0 is bound to another live
   * carrier this thread never steps it (ownership INV-RTS-001); the
   * spawned fibers are then settled by the sweep like every other fiber.
   * Never throws into the shutdown sweep: a refused carrier bind simply
   * skips the drain half.
   *
   * <p>Bound-stop68: the only caller ({@link #shutdown()}) invokes
   * this method exclusively after successful bound quiescence. When
   * quiescence is refused (a live bound carrier wedged, or a
   * reentrant mid-dispatch caller) the caller skips this method
   * entirely: staged death records are not drained or spawned, the
   * owed pass is not forced, and no finalizer fiber is stepped, so
   * nothing re-enters Haskell execution concurrently with a possibly
   * dispatching carrier. The records stay staged and the pass stays
   * owed (fail-closed, dropped only if the process exits on the
   * refused path); on the quiesced path the staged spawn, forced
   * census leg, and bounded drain above run unchanged.
   */
  private void drainFinalizersAtShutdown() {
    if (caps.isEmpty()) {
      return;
    }
    Capability c0 = caps.get(0);
    Thread self = Thread.currentThread();
    boolean boundHere = false;
    if (c0.carrier == null) {
      try {
        bindCarrier(0);
        boundHere = c0.carrier == self;
      } catch (RuntimeException refused) {
        boundHere = false;
      }
    }
    try {
      if (c0.carrier != self) {
        return;
      }
      List<WeakTrace.Death> staged = drainWeakDeaths();
      if (!staged.isEmpty()) {
        spawnFinalizerFibers(c0, null, staged);
      }
      if (singleCap && tryAcquireBoundaryPermit()) {
        try {
          Weak.requestPass();
          ThreadCensus.CollectResult result = Weak.servicePassIfOwed(this, Weak.passGate());
          if (result != null && result.pass != null && !result.pass.deathRecords.isEmpty()) {
            spawnFinalizerFibers(c0, null, result.pass.deathRecords);
          }
        } finally {
          releaseBoundaryPermit();
        }
      }
      drainFinalizerFibers();
    } finally {
      if (boundHere) {
        unbindCarrier(0);
      }
    }
  }

  /**
   * Boundary-pass permit acquisition (Note [Boundary Pass Owner],
   * boundlock70): atomically -- under the same {@link RtsLock#LOCK}
   * section that checks them -- claims the single-capability permit
   * when this thread owns capability 0 and no capability holds a live
   * dispatch marker. The permit then spans the census snapshot through
   * its publish ({@link Weak#servicePassIfOwed} / idle
   * {@link ThreadCensus#collectRuntime} plus the caller's publish of
   * retained/death records): while held, bound dispatch admission
   * ({@link #takeBoundNextLocked}, {@link #deliverPendingToBlockedBound})
   * and owner dispatch entries ({@link #markDispatchBegin}) by any
   * other thread refuse, closing the check-then-release window in
   * which a bound carrier could start dispatching mid-snapshot. No lock
   * is held across the expensive census itself -- only the permit
   * field excludes dispatch. Refuses (preserving any owed pass) on
   * multi-capability schedulers, for non-owners, under any live marker,
   * and on re-entry by the holder itself (finalizer-dispatch
   * reentrancy: the outer pass owns the world; the nested boundary
   * simply preserves its pass for a later boundary). Never blocks.
   */
  boolean tryAcquireBoundaryPermit() {
    Thread self = Thread.currentThread();
    synchronized (RtsLock.LOCK) {
      if (!singleCap || caps.isEmpty() || caps.get(0).carrier != self
          || boundaryPermitHolder != null) {
        return false;
      }
      for (Capability cap : caps) {
        if (cap.dispatchingFiber != null) {
          return false;
        }
      }
      boundaryPermitHolder = self;
      return true;
    }
  }

  /**
   * Release the boundary permit if this thread holds it, and signal
   * bound carriers (under the same lock, frozen RtsLock -&gt; task-monitor
   * order) so a carrier refused during the pass retries admission.
   * Idempotent for non-holders.
   */
  void releaseBoundaryPermit() {
    synchronized (RtsLock.LOCK) {
      if (boundaryPermitHolder == Thread.currentThread()) {
        boundaryPermitHolder = null;
        signalBoundCarriersLocked();
      }
    }
  }

  /** Caller holds {@link RtsLock#LOCK}. True while another thread holds the permit. */
  private boolean boundaryPermitBlocksLocked() {
    return boundaryPermitHolder != null
        && boundaryPermitHolder != Thread.currentThread();
  }

  /**
   * M1 hook: the production BLOCK-boundary pass-service caller. Runs one
   * stopped-world collection ({@link Weak#servicePassIfOwed}, reusing {@link
   * WeakSnapshotTaker#take} / {@link WeakTrace#runPass} / {@link
   * ThreadCensus#collect} exactly) when a pass is owed, then delivers
   * any claimed deaths via spawned finalizer fibers (never retained
   * in {@link #pendingWeakDeaths}).
   *
   * <p>Stopped-world contract: services only single-capability schedulers
   * on their owner thread with no live dispatch marker (see
   * {@link #tryAcquireBoundaryPermit}; the multi-cap handshake makes
   * this a real stop later), and only when {@code blocked} is a
   * well-formed boundary ({@link FiberState#BLOCKED} with a resume
   * descriptor). A multi-cap scheduler, a malformed boundary, or no owed
   * pass skips service and preserves the owed pass for a later boundary;
   * nothing throws, nothing publishes, nothing is dropped.
   *
   * <p>Caller holds no {@link RtsLock#LOCK}.
   *
   * @return the collection result, or {@code null} when service was
   *     skipped or no pass was owed
   * @throws NullPointerException when {@code blocked} is null
   */
  ThreadCensus.CollectResult serviceBlockBoundaryPass(Fiber blocked) {
    if (blocked == null) {
      throw new NullPointerException("serviceBlockBoundaryPass fiber");
    }
    if (!singleCap || !tryAcquireBoundaryPermit()) {
      return null;
    }
    ThreadCensus.CollectResult result;
    try {
      if (blocked.state != FiberState.BLOCKED || !Dispatcher.hasResumeNext(blocked.next)) {
        return null;
      }
      result = Weak.servicePassIfOwed(this, blocked);
      if (result == null || result.pass == null || result.pass.deathRecords.isEmpty()) {
        return result;
      }
      spawnFinalizerFibers(caps.get(0), null, result.pass.deathRecords);
    } finally {
      releaseBoundaryPermit();
    }
    // w275-s3b: drain synchronously so claimed finalizers cannot be
    // stranded behind the parked fiber or dropped at shutdown.
    drainFinalizerFibers();
    return result;
  }

  /**
   * Yield-boundary pass service for the production {@code performGC} route.
   * When this single-capability scheduler owes a pass and {@code f} yielded
   * with a resume descriptor, runs one stopped-world collection over a
   * synthetic gate fiber (the yielding fiber itself is mid-flight and can
   * never serve as the BLOCKED pass entry). Claimed deaths are delivered
   * via spawned finalizer fibers exactly as in {@link
   * #serviceBlockBoundaryPass} (never retained in {@link #pendingWeakDeaths}),
   * and every death with a Haskell action
   * spawns a finalizer fiber AHEAD of {@code f} so actions delivered by
   * this {@code performGC} run before {@code performGC} returns to {@code
   * f}. Skips (preserving the owed pass) on a multi-cap scheduler, with
   * no owed pass, or when {@code f} carries no resume descriptor.
   *
   * <p>Caller holds no {@link RtsLock#LOCK}.
   *
   * @return the collection result, or {@code null} when service was
   *     skipped or no pass was owed
   * @throws NullPointerException when {@code c} or {@code f} is null
   */
  ThreadCensus.CollectResult serviceYieldBoundaryPass(Capability c, Fiber f) {
    if (c == null || f == null) {
      throw new NullPointerException("serviceYieldBoundaryPass");
    }
    if (!singleCap || !tryAcquireBoundaryPermit()) {
      return null;
    }
    ThreadCensus.CollectResult result;
    try {
      if (!Weak.isPendingPass() || !Dispatcher.hasResumeNext(f.next)) {
        return null;
      }
      result = Weak.servicePassIfOwed(this, Weak.passGate());
      if (result == null || result.pass == null) {
        return result;
      }
      if (result.pass.deathRecords.isEmpty()) {
        wakeDeadlockedFibers(result, f);
        return result;
      }
      spawnFinalizerFibers(c, f, result.pass.deathRecords);
    } finally {
      releaseBoundaryPermit();
    }
    // w275-s3b: run the spawned finalizers now, before the yielding
    // {@code performGC} caller resumes — the queue-ahead ordering alone
    // depended on the driver stepping again (and lost the fibers entirely
    // when it stopped at a DONE root or shut down).
    drainFinalizerFibers();
    return result;
  }

  boolean wakeDeadlockedFibers(ThreadCensus.CollectResult result, Fiber exclude) {
    if (result != null && result.pass != null && !result.pass.aborted) {
      RootSnapshot cacheSnap = result.pass.censusSnapshot();
      boolean[] cacheRetained = result.pass.censusRetainedCopy();
      if (cacheSnap != null && cacheRetained != null) {
        java.util.Set<Fiber> retainedSet =
            java.util.Collections.newSetFromMap(new java.util.IdentityHashMap<>());
        java.util.List<Fiber> cacheOwners = cacheSnap.fiberOwners();
        for (int i = 0; i < cacheOwners.size() && i < cacheRetained.length; i++) {
          if (cacheRetained[i] && cacheOwners.get(i) != null) {
            retainedSet.add(cacheOwners.get(i));
          }
        }
        lastCensusRetained = java.util.Set.copyOf(retainedSet);
      }
    }
    if (!isFastRuntime()
        || result == null
        || result.pass == null
        || result.pass.aborted
        || !result.pass.deathRecords.isEmpty()) {
      return false;
    }
    RootSnapshot snap = result.pass.censusSnapshot();
    boolean[] retained = result.pass.censusRetainedCopy();
    if (snap == null || retained == null) {
      return false;
    }
    List<Fiber> owners = snap.fiberOwners();
    boolean wokeAny = false;
    synchronized (RtsLock.LOCK) {
      // Note [Deadlock Raises Only At Idle]: a BLOCK/YIELD-boundary census
      // is not an idle scheduler. While any capability still holds runnable
      // work (run queue, direct handoff, an unapplied inbox wake, or a
      // live dispatch marker -- a bound carrier mid-dispatch is work its
      // owner cannot pre-empt) a
      // blocked MVar/STM waiter may yet be woken normally, so raising
      // BlockedIndefinitely here would pre-empt that wakeup (and any
      // weak finalizer the runnable work is about to run). The idle leg
      // re-checks under the same lock before its fresh-census raise.
      //
      // Note [Yield-boundary self-requeue is not runnable work] (w299-p09,
      // conc019): at a YIELD boundary the step loop requeues the yielding
      // fiber (ready(f)) BEFORE serviceYieldBoundaryPass runs, so `exclude`
      // itself is the run queue's sole entry on the performGC route. That
      // entry must not veto the raise: the census pass above is fresh
      // (this boundary just ran it, under the boundary permit, with no
      // intervening dispatch), and its retained bitmap already proves a
      // waiter unreachable from every runnable root -- `exclude` included.
      // If `exclude` could wake the waiter, the waiter's resource would
      // be marked through its stack and the waiter retained (skipped
      // below). Any OTHER queued fiber still vetoes exactly as before.
      if (directHandoff != null) {
        return false;
      }
      for (Capability cap : caps) {
        if (cap.hasPendingWork() || cap.dispatchingFiber != null) {
          return false;
        }
        for (Fiber queued : cap.runq) {
          if (queued != exclude) {
            return false;
          }
        }
      }
      for (int i = 0; i < owners.size() && i < retained.length; i++) {
        if (retained[i]) {
          continue;
        }
        Fiber bf = owners.get(i);
        if (bf == null || bf == exclude || bf.state != FiberState.BLOCKED) {
          continue;
        }
        Object block = bf.blockedOn;
        Object payload;
        if (block instanceof Thunk) {
          payload = RtsExceptions.nonTermination();
        } else if (block instanceof StmRetryGroup || block instanceof TVar) {
          payload = RtsExceptions.blockedIndefinitelyOnSTM();
        } else if (block instanceof MVar) {
          // A ThrowToBlocker sender is not an MVar waiter: it parks for the
          // target's raise/death acknowledgement, which the target's own
          // deadlock raise (or death drain) releases. Raising
          // BlockedIndefinitelyOnMVar on the sender would cancel the
          // in-flight throwTo and deliver the wrong exception (INV-RTS-002).
          payload = RtsExceptions.blockedIndefinitelyOnMVar();
        } else {
          continue;
        }
        CancelResult cr = bf.clearBlockForAsync();
        if (cr == CancelResult.REMOVED) {
          bf.deliveringAsync = true;
          bf.raised = new HsException(HsException.USER, payload);
          // Slice 4: async delivery stamps the target's CCS, same gate as Fiber.raise.
          CostCentreStack.stampRaiseSite(bf, bf.raised);
          // See Note [Fused Yield Requeue]: already under RtsLock.LOCK.
          if (readyLocked(bf)) {
            wokeAny = true;
          }
        }
      }
    }
    return wokeAny;
  }

  boolean serviceIdleAllowUserFfi(Fiber root) {
    if (!isFastRuntime()
        || !singleCap
        || root == null
        || root.state != FiberState.BLOCKED
        || !Dispatcher.hasResumeNext(root.next)) {
      return false;
    }
    ThreadCensus.CollectResult idlePass = null;
    if (Weak.isPendingPass()) {
      ThreadCensus.CollectResult result = serviceBlockBoundaryPass(root);
      if (result != null && result.pass != null && !result.pass.deathRecords.isEmpty()) {
        return true;
      }
      if (wakeDeadlockedFibers(result, null)) {
        return true;
      }
      idlePass = result;
    }
    // D-088: fibers the census retained (foreign/timer/NIO roots) are not
    // deadlocked: skip them here exactly as wakeDeadlockedFibers does, so a
    // waiter kept alive by the census is never raised on by this walk. The
    // last census retained set covers a census that ran on the preceding
    // BLOCK transition (which cleared pendingPass); when both are empty, run
    // a fresh census before raising.
    java.util.Set<Fiber> idleRetained =
        java.util.Collections.newSetFromMap(new java.util.IdentityHashMap<>());
    if (idlePass != null && idlePass.pass != null) {
      RootSnapshot snap = idlePass.pass.censusSnapshot();
      boolean[] retained = idlePass.pass.censusRetainedCopy();
      if (snap != null && retained != null) {
        java.util.List<Fiber> owners = snap.fiberOwners();
        for (int i = 0; i < owners.size() && i < retained.length; i++) {
          if (retained[i] && owners.get(i) != null) {
            idleRetained.add(owners.get(i));
          }
        }
      }
    }
    // D-128: a step since the last census clears lastCensusRetained (see
    // step/stepCapability), so guard the stale-or-absent read. This union
    // is only the unpublished fallback: a published fresh collect below
    // REPLACES it with current live roots instead of whatever an earlier
    // census observed.
    if (lastCensusRetained != null) {
      idleRetained.addAll(lastCensusRetained);
    }
    // D-128: an earlier pass's retained set goes stale when a root is
    // freed without stepping a fiber, so always re-collect.
    // D-147: an unpublished idle census still raised deadlock below: a
    // null, unpublished, SNAPSHOT_FAILED, or aborted/thrown collect leaves
    // the previous/empty set and must NOT run the raise walk. Return
    // immediately on any non-published collect or collect exception.
    // boundlock70: the idle census takes the same boundary permit as the
    // BLOCK/YIELD legs (atomically with owner + no-live-marker), spanning
    // snapshot and publish below. Without it a dequeued mid-dispatch bound
    // fiber was invisible to this collect and to the final raise walk:
    // concurrent census plus spurious BlockedIndefinitely raises on
    // waiters that fiber was about to wake. Refusal does no census and
    // no raise; the idle driver retries at its next beat.
    if (!tryAcquireBoundaryPermit()) {
      return false;
    }
    try {
      return collectIdleUnderPermit(root, idleRetained);
    } finally {
      releaseBoundaryPermit();
    }
  }

  private boolean collectIdleUnderPermit(Fiber root, java.util.Set<Fiber> idleRetained) {
    ThreadCensus.CollectResult fresh;
    try {
      fresh = ThreadCensus.collectRuntime(this, root);
    } catch (RuntimeException | Error ignored) {
      return false;
    }
    if (fresh == null || !fresh.published() || fresh.pass == null || fresh.pass.aborted) {
      return false;
    }
    // D-129: deaths found idle still need their finalizer fibers:
    // spawn and schedule them (returning true) instead of dropping
    // them or falsely raising DeadlockException below. Deaths without
    // a Haskell action (action == null, e.g. mkWeakNoFinalizer#)
    // spawn nothing, so fall through to deadlock processing instead
    // of falsely reporting runnable work.
    if (!fresh.pass.deathRecords.isEmpty()) {
      if (spawnFinalizerFibers(caps.get(0), null, fresh.pass.deathRecords) > 0) {
        // w275-s3b: drain at this safe point instead of leaving the
        // fibers for a later step that may never come (idle driver exit).
        // The holder thread dispatches finalizers under the permit
        // (nested boundary attempts refuse and preserve their pass).
        drainFinalizerFibers();
        return true;
      }
    }
    // D-128: a published fresh census REPLACES the stale retention set
    // with only the fibers retained in this pass; the prior
    // lastCensusRetained (unioned above as the unpublished fallback)
    // goes stale when a root is freed without stepping a fiber.
    idleRetained.clear();
    RootSnapshot freshSnap = fresh.pass.censusSnapshot();
    boolean[] freshRetained = fresh.pass.censusRetainedCopy();
    if (freshSnap != null && freshRetained != null) {
      java.util.List<Fiber> freshOwners = freshSnap.fiberOwners();
      for (int i = 0; i < freshOwners.size() && i < freshRetained.length; i++) {
        if (freshRetained[i] && freshOwners.get(i) != null) {
          idleRetained.add(freshOwners.get(i));
        }
      }
    }
    lastCensusRetained = java.util.Set.copyOf(idleRetained);
    synchronized (RtsLock.LOCK) {
      // See Note [B3 Handoff Visibility]: a stashed fiber is runnable work,
      // never a deadlock. boundlock70: same live-work legs as
      // wakeDeadlockedFibers -- any dispatch marker (a mid-dispatch fiber
      // is work about to wake its waiters) or unapplied inbox also
      // refuses the raise. (The permit excludes new bound markers while
      // held; this keeps the walk sound on its own terms.)
      if (directHandoff != null || !caps.get(0).runq.isEmpty()) {
        return true;
      }
      for (Capability cap : caps) {
        if (cap.hasPendingWork() || cap.dispatchingFiber != null) {
          return true;
        }
      }
      // ThrowToBlocker senders are never deadlock-raised here (see the
      // matching arm in wakeDeadlockedFibers): they park for the target's
      // raise/death acknowledgement, and the target's own raise above
      // releases them. Only genuine MVar/STM/black-hole waits are raised.
      for (int preferNonRoot = 0; preferNonRoot < 2; preferNonRoot++) {
        for (int pass = 0; pass < 1; pass++) {
          for (Fiber bf : registry) {
            if ((preferNonRoot == 0) != (bf != root)) {
              continue;
            }
            if (bf.state != FiberState.BLOCKED) {
              continue;
            }
            if (idleRetained.contains(bf)) {
              continue;
            }
            if (Boolean.FALSE.equals(censusEligibility.get(bf))) {
              continue;
            }
            Object block = bf.blockedOn;
            Object payload;
            if (block instanceof Thunk) {
              payload = RtsExceptions.nonTermination();
            } else if (block instanceof StmRetryGroup || block instanceof TVar) {
              payload = RtsExceptions.blockedIndefinitelyOnSTM();
            } else if (block instanceof MVar) {
              payload = RtsExceptions.blockedIndefinitelyOnMVar();
            } else {
              continue;
            }
            CancelResult cr = bf.clearBlockForAsync();
            if (cr == CancelResult.REMOVED) {
              bf.deliveringAsync = true;
              bf.raised = new HsException(HsException.USER, payload);
              // Slice 4: async delivery stamps the target's CCS, same gate as Fiber.raise.
              CostCentreStack.stampRaiseSite(bf, bf.raised);
              // See Note [Fused Yield Requeue]: already under RtsLock.LOCK.
              if (readyLocked(bf)) {
                return true;
              }
            }
          }
        }
      }
    }
    return false;
  }

  /**
   * Normal-return frame for spawned Haskell-finalizer fibers. Sits right
   * above the {@link CatchFrame} on the finalizer stack: a normal return
   * pops this frame plus the catch frame and falls into {@code Stop},
   * while a synchronous {@code Raise} or an asynchronous {@code
   * AsyncUnwind} pops this frame and stops at the {@link CatchFrame},
   * whose {@code unwind} installs {@link #FINALIZER_SWALLOW_HANDLER}.
   * A custom guard is not used here because {@link AsyncUnwind} only
   * stops at {@link CatchFrame#isFrame} frames on {@code throwTo}.
   */
  private static final class FinalizerReturn extends Code {
    private FinalizerReturn() {}

    @Override
    public int run(int label, Fiber f) {
      if (label != 0) {
        return f.fault("weak finalizer return label " + label);
      }
      f.popR(); // FINALIZER_NORMAL_RETURN
      f.popR(); // CatchFrame.frame()
      f.popR(); // FINALIZER_SWALLOW_HANDLER
      f.popW(); // savedMask
      return Abi.RETURN;
    }

    @Override
    public int unwind(Fiber f) {
      f.popR(); // FINALIZER_NORMAL_RETURN
      return Abi.RAISE;
    }

    @Override
    public Info info(int label) {
      if (label != 0) {
        throw new IllegalArgumentException("weak finalizer return label " + label);
      }
      return FINALIZER_NORMAL_RETURN;
    }
  }

  private static final FinalizerReturn FINALIZER_NORMAL_RETURN_CODE = new FinalizerReturn();

  private static final Info FINALIZER_NORMAL_RETURN =
      Info.block(FINALIZER_NORMAL_RETURN_CODE, 0, Abi.RETURN_POINT, "<weak-finalizer-return>", 0, 0, 0, 0);

  /**
   * Swallow handler for spawned Haskell-finalizer fibers, entered via the
   * standard {@link CatchFrame} on synchronous {@code Raise} or
   * asynchronous {@code AsyncUnwind}. Clears the delivered exception and
   * returns through the installed {@link MaskFrame} into {@code Stop},
   * so a dead weak's action never kills its neighbors.
   */
  private static final class FinalizerSwallow extends Code {
    private FinalizerSwallow() {}

    @Override
    public int run(int label, Fiber f) {
      if (label != 0) {
        return f.fault("weak finalizer swallow label " + label);
      }
      f.r[0] = null;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      if (label != 0) {
        throw new IllegalArgumentException("weak finalizer swallow label " + label);
      }
      return FINALIZER_SWALLOW_HANDLER;
    }
  }

  private static final FinalizerSwallow FINALIZER_SWALLOW_CODE = new FinalizerSwallow();

  private static final Info FINALIZER_SWALLOW_HANDLER =
      Info.blockWithFormal(
          FINALIZER_SWALLOW_CODE, 0, Abi.FUNCTION, "<weak-finalizer-swallow>", 0, 1, 1, 0, 0);

  /**
   * Entry block for spawned Haskell-finalizer fibers: void-applies the
   * delivery action in {@code r[0]} (cleared first, never retained), then
   * returns into the {@link #FINALIZER_NORMAL_RETURN} frame above the
   * {@link CatchFrame}.
   */
  private static final class FinalizerBoot extends Code {
    private FinalizerBoot() {}

    @Override
    public int run(int label, Fiber fiber) {
      if (label != 0) {
        return fiber.fault("weak finalizer boot label " + label);
      }
      Object action = fiber.r[0];
      fiber.r[0] = null;
      return Apply.applyVoid(fiber, action);
    }

    @Override
    public Info info(int label) {
      if (label != 0) {
        throw new IllegalArgumentException("weak finalizer boot label " + label);
      }
      return FINALIZER_ENTRY;
    }
  }

  private static final FinalizerBoot FINALIZER_BOOT_CODE = new FinalizerBoot();

  private static final Info FINALIZER_ENTRY =
      Info.blockWithFormal(FINALIZER_BOOT_CODE, 0, Abi.FUNCTION, "<weak-finalizer>", 0, 1, 1, 0, 0);

  /**
   * Spawn one unmasked finalizer fiber per claimed death with a non-null
   * Haskell action. Each fiber runs on capability 0 under the standard
   * {@link CatchFrame} (pushed with {@link #FINALIZER_SWALLOW_HANDLER}
   * and {@link Abi#UNMASKED} above {@code Stop}, with {@link
   * #FINALIZER_NORMAL_RETURN} above the catch frame): normal returns pop
   * both frames into {@code Stop}, while synchronous {@code Raise} and
   * asynchronous {@code AsyncUnwind} both stop at the catch frame and
   * enter the swallow handler, so uncaught action exceptions die with
   * the fiber, never with a neighbor. When {@code resumeAfter} is queued
   * on {@code c}, it moves to the tail behind the newly spawned fibers
   * so actions delivered by this {@code performGC} run before {@code
   * performGC} returns to it ({@code null} for the BLOCK path, whose
   * parked fiber is not queued). Takes {@link RtsLock#LOCK}.
   *
   * @return the number of finalizer fibers actually spawned (deaths with a
   *     {@code null} action, such as {@code mkWeakNoFinalizer#}, spawn
   *     nothing; D-129)
   */
  private int spawnFinalizerFibers(
      Capability c, Fiber resumeAfter, List<WeakTrace.Death> deaths) {
    synchronized (RtsLock.LOCK) {
      int spawned = 0;
      for (WeakTrace.Death d : deaths) {
        if (d.action == null) {
          continue;
        }
        Fiber fin = Fiber.newScheduledFiber(Abi.DEFAULT_FUEL, configuredStackLimit, false);
        fin.capId = 0;
        fin.mask = Abi.UNMASKED;
        fin.scheduler = this;
        fin.asyncHarness = caps.get(0).async;
        fin.state = FiberState.RUNNING;
        fin.yieldToScheduler = true;
        fin.pushInfo(Stop.frame(0, 0));
        CatchFrame.push(fin, FINALIZER_SWALLOW_HANDLER, Abi.UNMASKED);
        fin.pushInfo(FINALIZER_NORMAL_RETURN);
        fin.next = FINALIZER_ENTRY;
        // W14-2: the finalizer fiber starts unmounted; stage the action
        // into the parked handoff slot (restored to r[0] at mount).
        fin.writeHandoffRef0(d.action);
        fin.capabilityLocked = false;
        fin.osBound = false;
        // Wave 19 Track 4: each finalizer fiber is a spawned Haskell fiber.
        RtsSwitchPoints.noteFiberSpawned();
        fin.id = allocId();
        fin.threadId = ThreadId.forFiber(fin);
        registry.add(fin);
        censusEligible.add(fin);
        fin.inCensusEligible = true;
        // W21-3 epoch cache: a spawned finalizer changes census membership
        // exactly like any other spawn (caller holds RtsLock.LOCK).
        bumpThreadCensusLocked();
        // w275-s3b: register for the synchronous safe-point drain; the
        // queue position below still orders the ordinary stepping path.
        weakFamily.register(fin);
        enqueueLocked(fin);
        if (recordTrace) {
          trace.add("spawn-weak-finalizer " + fin.id + " cap=0");
        }
        spawned++;
      }
      if (spawned > 0 && resumeAfter != null && c.runq.remove(resumeAfter)) {
        c.runq.addLast(resumeAfter);
      } else if (spawned > 0 && resumeAfter != null && directHandoff == resumeAfter) {
        // w275-s3b: a stashed handoff fiber is consumed before the run
        // queue, so the runq-remove above would leave the caller ahead of
        // its finalizers; unstash it behind them instead (queue
        // membership and FIFO order are preserved by the enqueue).
        directHandoff = null;
        resumeAfter.runQueueCap = -1;
        c.runq.addLast(resumeAfter);
        resumeAfter.runQueueCap = c.id;
      }
      return spawned;
    }
  }

  /**
   * Owner-step phase: {@link Dispatcher#run} plus status arms (YIELD/BLOCK /
   * DONE/FAULT). Named drains after BLOCK return and at DONE. Caller holds no
   * {@link RtsLock#LOCK}.
   *
   * <p>R-7 / Goal 0023: a Java {@link Exception} from {@link Dispatcher#run} is a
   * carrier-loop fault — loud on stderr (like {@link Main}), fiber
   * {@link FiberState#DONE} with fault message, {@link #exitStatus()} set to
   * {@link Abi#EXIT_FAULT} (exit 4), waiters acked via base {@link #ackThrowers}.
   * {@link Error} is not caught (MF-6). The process is not aborted so sibling
   * fibers on the same capability can still run.
   *
   * <p>Goal 0024 D1: the raw status of a startup root is recorded BEFORE any
   * drain (FAULT in the Exception arm); Error propagates unrecorded.
   */
  void runOne(Capability c, Fiber f) {
    // D-014: refuse an occupied capability as the FIRST runOne action,
    // before the foreign-fault arm, next defaulting, or any effect: a
    // direct nested entry on a faulted queued sibling must not apply
    // terminal state or leave a stale queue. Pure check, no marker
    // mutation; the atomic begin below still guards the actual dispatch.
    if (isDispatchOccupied(c)) {
      traceNestedRunoneRefuseSlow(c, f);
      return;
    }
    // D-015: the owner activity spans the whole runOne body — foreign-fault
    // cleanup, dispatch, status arms, DONE/FAULT ack/cleanup, and the named
    // drains below. Nested-share when the step adapter already holds it; a
    // direct caller gets its own scope. A caught Dispatcher Exception still
    // settles normally; an escaping Error aborts and propagates unchanged.
    OwnerActivity act = beginOwnerActivity(c);
    boolean runNormal = false;
    try {
      String foreignFault = f.faultMessage();
      if (foreignFault != null) {
        runOneForeignFaultSlow(c, f, foreignFault);
        runNormal = true;
        return;
      }
      f.next = f.next == null ? Stop.frame(0, 0) : f.next;
      // D-014: refuse an occupied dispatch record BEFORE entering the
      // call and its finally cleanup (the public step/stepCapability
      // guards stay the outer refusal; this is the direct-nested-runOne
      // guard). Clearing removes ONLY this invocation's own marker, so a
      // nested refusal can never destroy the outer record. Not an
      // exception-type blocker: a refused nested entry simply returns.
      if (!markDispatchBegin(c, f)) {
        traceNestedRunoneRefuseSlow(c, f);
        runNormal = true;
        return;
      }
      int st;
      try {
        try {
          st = Dispatcher.run(f);
        } catch (Exception e) {
          runOneDispatchFaultSlow(c, f, e);
          runNormal = true;
          return;
        } catch (Throwable t) {
          // Note [Safe adjustor child settlement]: an escaping host
          // Error still captures+posts an adjustor child exactly
          // once before the abort propagates (root released at post).
          synchronized (RtsLock.LOCK) {
            if (adjustorSettles.containsKey(f)) {
              f.fault("REFUSED: requestAdjustor callback host error: " + t);
              publishDoneLocked(f);
            }
          }
          throw t;
        }
      } finally {
        markDispatchEnd(c, f);
      }
      runOneFinishSlow(c, f, st);
      runNormal = true;
    } finally {
      if (runNormal) {
        act.markNormal();
      }
      act.close();
    }
  }

  /**
   * Wave 43 slice 27: shared nested-refuse trace for the two D-014
   * {@link #runOne} guards. The guard verdicts stay inline (the FIRST
   * runOne action and the pre-dispatch marker check); only the cold
   * record-trace emission moves out of line. The trace text and the
   * lock discipline ({@link RtsLock#LOCK}, guarded by
   * {@code recordTrace}) are verbatim.
   */
  private void traceNestedRunoneRefuseSlow(Capability c, Fiber f) {
    if (recordTrace) {
      synchronized (RtsLock.LOCK) {
        trace.add("nested-runone-refuse cap=" + c.id + " fiber=" + f.id);
      }
    }
  }

  /**
   * Wave 43 slice 27: owner-applied foreign-lane fault arm of
   * {@link #runOne}, out of line. The lane worker recorded the message
   * as data and woke the fiber through the normal handoff; the owner
   * applies the standard fault cleanup here. No other path dispatches
   * a faulted fiber: dispatch-path faults return FAULT and go DONE in
   * the finish arm below, and carrier-loop faults go DONE in the
   * dispatch-fault arm. Verbatim body: same belch (suppressed only for a
   * typed heap-overflow mark), same exit-status publication
   * ({@link Abi#EXIT_FAULT}, or {@link Abi#EXIT_HEAP_OVERFLOW} on the
   * typed mark), same root-status record, same
   * {@link RtsLock#LOCK} DONE publication and trace, same black-hole
   * revert, same thrower ack, same owner-inbox drain.
   */
  private void runOneForeignFaultSlow(Capability c, Fiber f, String foreignFault) {
    // See Note [Heap-overflow exit] in runOneDispatchFaultSlow: the typed
    // mark on the fiber decides, never the fault text.
    boolean heapOverflow = f.heapOverflowFault();
    if (!heapOverflow) {
      System.err.println("ghc-jvm: fault: " + foreignFault);
    }
    exitStatus = heapOverflow ? Abi.EXIT_HEAP_OVERFLOW : Abi.EXIT_FAULT;
    recordRootStatus(f, Abi.FAULT);
    synchronized (RtsLock.LOCK) {
      publishDoneLocked(f);
      if (recordTrace) {
        trace.add("fault " + f.id);
      }
    }
    f.revertOwnedBlackholes();
    ackThrowers(f, "dead");
    drainOwnerInbox(c);
  }

  /**
   * Wave 43 slice 27: dispatch-fault arm of {@link #runOne}, out of
   * line. A caught Dispatcher {@code Exception} still settles normally
   * (D-015): the message is recorded on the fiber first, then the
   * identical fault cleanup as the foreign-fault arm runs. Verbatim
   * body and order: message render, fiber fault record,
   * exit-status publication ({@link Abi#EXIT_FAULT}, or
   * {@link Abi#EXIT_HEAP_OVERFLOW} on a typed {@code HeapOverflowExit}),
   * root-status record,
   * {@link RtsLock#LOCK} DONE publication and trace, black-hole
   * revert, thrower ack, owner-inbox drain. {@link Error} is not
   * caught (MF-6) and still aborts through the owner-activity
   * finally/abort pair.
   */
  private void runOneDispatchFaultSlow(Capability c, Fiber f, Exception e) {
    String msg = String.valueOf(e);
    // Note [Heap-overflow exit]: a HeapOverflowExit is a decided process
    // exit (report + 251 at the Main boundary), not a fault diagnostic;
    // record the typed mark on the fiber (Main maps the mark, never the
    // fault text) but print nothing here.
    boolean heapOverflow = e instanceof HeapOverflowExit;
    if (!heapOverflow) {
      System.err.println("ghc-jvm: fault: " + msg);
    }
    if (heapOverflow) {
      f.faultHeapOverflow(msg);
    } else {
      f.fault(msg);
    }
    exitStatus = heapOverflow ? Abi.EXIT_HEAP_OVERFLOW : Abi.EXIT_FAULT;
    recordRootStatus(f, Abi.FAULT);
    synchronized (RtsLock.LOCK) {
      publishDoneLocked(f);
      if (recordTrace) {
        trace.add("fault " + f.id);
      }
    }
    f.revertOwnedBlackholes();
    ackThrowers(f, "dead");
    drainOwnerInbox(c);
  }

  /**
   * Wave 43 slice 27: post-dispatch finish of {@link #runOne}, out of
   * line so the hot dispatch wrapper stays under HotSpot C2
   * {@code FreqInlineSize}. Verbatim order: Goal 0024 D1 raw root-status
   * record BEFORE any drain, the D-014 terminal pre-publish (D-101 /
   * D-170 revert-before-release under the fast runtime, DONE publication
   * under {@link RtsLock#LOCK} before the post-return drain), the named
   * drain, then the YIELD / BLOCK / DONE / FAULT / EXIT_REQUEST / unknown
   * status arms with their original trace/ack/revert work. The dispatch
   * marker is already cleared on entry, so BLOCK/YIELD legs still wake
   * and requeue normally; they are not terminal.
   */
  private void runOneFinishSlow(Capability c, Fiber f, int st) {
    // Goal 0024 D1: record the raw root status BEFORE any drain.
    recordRootStatus(f, st);
    // D-014: terminal raw statuses publish DONE under the lock BEFORE
    // the post-return drain, closing the self-message and direct-DONE
    // windows (a drained self throwTo then meets the existing DONE
    // guard). The arms below keep their idempotent DONE publication
    // and original trace/ack/revert work.
    if (st == Abi.DONE || st == Abi.FAULT || st == Abi.EXIT_REQUEST) {
      // See Note [Scheduler Fast-Runtime Single Probe]: one profile probe
      // per terminal turn; both arms below share the local.
      boolean fastRt = fastRuntimeAtInit || isFastRuntime();
      // D-101: revert owned black holes BEFORE releasing done storage on
      // the FAULT path: release wipes the explicit stack the revert walks,
      // stranding waiters on BLACKHOLE thunks. The FAULT arm below keeps
      // its own revert (a safe no-op once reverted here).
      // D-170: EXIT_REQUEST shares the same hazard: revert before release
      // as well, under the fast runtime (allowUserFfi or packaged
      // fastRuntime), so owned BLACKHOLE waiters wake before storage is
      // wiped. Pure runs keep no-release behavior (arm still reverts).
      if ((st == Abi.FAULT || st == Abi.EXIT_REQUEST) && fastRt) {
        f.revertOwnedBlackholes();
      }
      synchronized (RtsLock.LOCK) {
        publishDoneLocked(f);
        if (fastRt) {
          f.releaseDoneStorage();
        }
      }
    }
    // Named drain: after a BLOCK return completes (and before next dispatch).
    // The marker is already cleared here, so BLOCK/YIELD legs still
    // wake and requeue normally; they are not terminal.
    drainOwnerInbox(c);
    if (st == Abi.YIELD) {
      if (!ready(f)) {
        if (recordTrace) {
          synchronized (RtsLock.LOCK) {
            trace.add("ready-refuse-yield " + f.id);
          }
        }
      }
      if (recordTrace) {
        synchronized (RtsLock.LOCK) {
          trace.add("yield " + f.id);
        }
      }
      // M1 hook: YIELD-boundary pass service for the production performGC
      // route (single-cap stopped world only; malformed yields skip with
      // the owed pass preserved). Claimed deaths spawn finalizer fibers
      // ahead of f, so performGC-due actions run before f resumes.
      serviceYieldBoundaryPass(c, f);
    } else if (st == Abi.BLOCK) {
      if (recordTrace) {
        synchronized (RtsLock.LOCK) {
          trace.add("block " + f.id);
        }
      }
      // M1 hook: BLOCK-boundary pass service (single-cap stopped world only;
      // malformed boundaries skip with the owed pass preserved). Claimed
      // deaths spawn finalizer fibers (never retained).
      serviceBlockBoundaryPass(f);
    } else if (st == Abi.DONE) {
      synchronized (RtsLock.LOCK) {
        f.state = FiberState.DONE;
        bumpThreadCensusLocked();
        if (recordTrace) {
          trace.add("done " + f.id);
        }
      }
      ackThrowers(f, "dead");
      drainOwnerInbox(c);
      // Slice G: the death drain above leaves the shell quiescent; pool it.
      maybeRecycleCarrier(f);
    } else if (st == Abi.FAULT) {
      synchronized (RtsLock.LOCK) {
        f.state = FiberState.DONE;
        bumpThreadCensusLocked();
        if (recordTrace) {
          trace.add("fault " + f.id);
        }
      }
      f.revertOwnedBlackholes();
      ackThrowers(f, "dead");
      drainOwnerInbox(c);
    } else if (st == Abi.EXIT_REQUEST) {
      // Non-catchable terminal: the request is already published on this
      // scheduler by the exit leg. Mark DONE with no Haskell unwind, no
      // catch/finally delivery, no status rewrite; the driver observes
      // exitRequest and performs the ordered shutdown.
      // D-170: revert owned black holes (safe no-op when the shared
      // terminal block already reverted under the fast runtime) so an
      // EXIT_REQUEST fiber never strands BLACKHOLE waiters, on every
      // profile including pure.
      synchronized (RtsLock.LOCK) {
        f.state = FiberState.DONE;
        bumpThreadCensusLocked();
        if (recordTrace) {
          trace.add("exit-request " + f.id);
        }
      }
      f.revertOwnedBlackholes();
      ackThrowers(f, "dead");
      drainOwnerInbox(c);
    } else {
      if (recordTrace) {
        synchronized (RtsLock.LOCK) {
          trace.add("status " + st + " " + f.id);
        }
      }
    }
    // Note [Safe adjustor child settlement]: settlement already
    // happened under the lock in publishDoneLocked above.
  }

  /**
   * Bound-carrier dispatch loop (slot boundrun62): run {@code task}'s bound
   * fiber on its attached carrier until it terminates (DONE/FAULT/
   * EXIT_REQUEST, returned) or this scheduler stops. Package-private; the
   * public validated entry is {@code Dispatcher.runBoundCarrier}. Entry
   * refuses (without mutation) unless {@code task} is attached to a live,
   * {@code osBound}, scheduler-registered fiber of THIS scheduler, and
   * claims the loop exactly once ({@link BoundTask#tryClaimCarrierLoop}):
   * a second entry -- concurrent or sequential -- refuses, so the child
   * action is never dispatched twice. An unbound or unregistered fiber
   * fails closed here; there is no unbound fallback dispatch.
   *
   * <p>Each turn removes ONLY the bound fiber (direct-handoff stash if it
   * names it, else its exact run-queue entry on its own capability),
   * applies the same STM-resume arm as the owner step, then dispatches
   * through the same per-capability dispatch marker and finish arms as
   * {@link #runOne} -- minus the two owner-only legs this carrier must
   * never take: it does not open an {@link OwnerActivity} on a foreign
   * capability and does not drain that capability's inbox (WE-3; the cap
   * owner drains at its next step, and wake/throwTo enqueue signals this
   * carrier under {@link RtsLock#LOCK}). When the fiber is not queued
   * (BLOCKED on a park, STM-retry, or a taken dispatch marker) the loop
   * waits on the task signal generation -- never on a Java interrupt,
   * which delivers nothing (INV-RTS-001). Boundary-pass service stays
   * with the capability owner's next boundary: this carrier holds the
   * dispatch marker and is not the owner, so an owed pass is preserved
   * (never consumed here) and finalizer fibers are never stepped from
   * here. A non-Error escape from resume/dispatch/finish publishes the
   * same dispatch fault as an {@code Error} and returns
   * {@link Abi#FAULT}; only {@code Error} propagates, after publication.
   */
  int runBoundTask(BoundTask task) {
    if (task == null) {
      throw new NullPointerException("runBoundTask task");
    }
    Fiber f = task.boundFiber();
    synchronized (RtsLock.LOCK) {
      if (f == null || f.scheduler != this || !f.osBound || boundTasks.get(f) != task) {
        throw new IllegalStateException("runBoundTask: task is not a registered bound task of this scheduler");
      }
      if (!task.tryClaimCarrierLoop()) {
        throw new IllegalStateException("runBoundTask: carrier loop already claimed");
      }
    }
    int terminal = Abi.DONE;
    for (;;) {
      long generation = task.carrierSignalGeneration();
      Fiber next;
      synchronized (RtsLock.LOCK) {
        if (stopped || f.state == FiberState.DONE) {
          return f.faultMessage() != null ? Abi.FAULT : terminal;
        }
        next = takeBoundNextLocked(task);
      }
      if (next == null) {
        // A throwTo enqueued while this fiber was dispatching stays
        // pending on the fiber (owner defers, see applyThrowToMessage);
        // if the dispatch then returned BLOCK, nobody is queued to
        // deliver it. Deliver it here, on the carrier, before waiting.
        if (deliverPendingToBlockedBound(f)) {
          continue;
        }
        // Note [Safe adjustor child settlement]: a queued callback
        // child of the parked bound fiber must run on some carrier;
        // this carrier is idle while it waits, so drive that child
        // inline under the dispatch marker (never a second bind).
        if (driveAdjustorChildInline(f)) {
          continue;
        }
        // A blocked callback child of this carrier may hold a pending
        // throwTo that could not be delivered at its BLOCK turn (e.g.
        // a boundary permit blocked the marker claim then); retry the
        // blocked-bound protocol here before waiting, since the permit
        // release signals this carrier and nobody else is queued to
        // deliver to the absent-from-runq child.
        if (deliverPendingToBlockedAdjustorChild()) {
          continue;
        }
        task.awaitCarrierSignal(generation);
        continue;
      }
      Capability cap = caps.get(f.capId);
      int st;
      try {
        StmTxn.Outcome resumed = resumeStm(f);
        if (resumed == StmTxn.Outcome.RETRY) {
          continue;
        }
        if (resumed == StmTxn.Outcome.COMMITTED
            || resumed == StmTxn.Outcome.ABORTED
            || resumed == StmTxn.Outcome.CONFLICT) {
          synchronized (RtsLock.LOCK) {
            enqueueLocked(f);
          }
          continue;
        }
        st = dispatchBoundOnce(f);
      } catch (Error error) {
        boundDispatchFaultSlow(f, error);
        throw error;
      } catch (Throwable failure) {
        boundDispatchFaultSlow(f, failure);
        return Abi.FAULT;
      } finally {
        markDispatchEnd(cap, f);
      }
      terminal = st;
      if (st == Abi.DONE || st == Abi.FAULT || st == Abi.EXIT_REQUEST) {
        return st;
      }
    }
  }

  /**
   * Carrier-side pending delivery at the BLOCK transition (Note [Bound
   * carrier handoff]): a throwTo that arrived while the bound fiber was
   * dispatching was left pending by the owner (the carrier owns the stack
   * -- no unlocked delivery), and the dispatch then returned BLOCK, so the
   * fiber is off-queue BLOCKED with work pending and nothing signalled to
   * run it. Claim the dispatch marker and deliver under
   * {@link RtsLock#LOCK} on this carrier -- atomically against the owner's
   * enqueue-then-dispatching-check, so the request is delivered exactly
   * once (by the carrier here, or by the owner after the marker clears) --
   * and requeue the fiber for this carrier when the raise cleared the
   * wait (READY, no wait token). A linked pending wake (BLOCKED with its
   * token) stays parked for its wake, which enqueues and signals; the
   * raised exception is then delivered at the dispatch safe point.
   * Returns true iff the fiber was requeued.
   */
  private boolean deliverPendingToBlockedBound(Fiber f) {
    synchronized (RtsLock.LOCK) {
      if (stopped || f.state != FiberState.BLOCKED) {
        return false;
      }
      Capability cap = caps.get(f.capId);
      if (cap.dispatchingFiber != null || boundaryPermitBlocksLocked()
          || !AsyncHarness.deliverable(f)) {
        return false;
      }
      cap.dispatchingFiber = f;
      try {
        int st = harnessOf(f).tryDeliver(f, "bound-block-pending");
        if (st == Abi.RAISE && f.waitToken == null && f.state == FiberState.READY) {
          enqueueLocked(f);
          return true;
        }
        return false;
      } finally {
        if (cap.dispatchingFiber == f) {
          cap.dispatchingFiber = null;
        }
      }
    }
  }

  /**
   * Blocked-callback pending retry for {@link #runBoundTask} (see the
   * post-BLOCK delivery in {@link #driveAdjustorChildInline}): scan this
   * scheduler's adjustor settles for a BLOCKED child bound to the calling
   * carrier with a deliverable pending request, and run the
   * blocked-bound protocol ({@link #deliverPendingToBlockedBound}) on it.
   * Returns true iff a child was requeued (the loop then drives it
   * inline). The scan snapshots under {@link RtsLock#LOCK} and delivers
   * outside it (the protocol re-acquires, RtsLock -&gt; task monitor order
   * preserved); a child whose marker claim is permit-blocked simply
   * stays pending for the next signalled retry.
   */
  private boolean deliverPendingToBlockedAdjustorChild() {
    java.util.List<Fiber> blockedChildren;
    synchronized (RtsLock.LOCK) {
      if (stopped || adjustorSettles.isEmpty()) {
        return false;
      }
      blockedChildren = new java.util.ArrayList<>();
      Thread self = Thread.currentThread();
      for (Fiber child : adjustorSettles.keySet()) {
        if (child.state == FiberState.BLOCKED
            && adjustorChildEligibleLocked(child, self)
            && AsyncHarness.deliverable(child)) {
          blockedChildren.add(child);
        }
      }
    }
    for (Fiber child : blockedChildren) {
      if (deliverPendingToBlockedBound(child)) {
        return true;
      }
    }
    return false;
  }

  /** Caller holds {@link RtsLock#LOCK}. Removes ONLY the bound fiber, or null. */
  private Fiber takeBoundNextLocked(BoundTask task) {
    Fiber f = task.boundFiber();
    // Note [Bound carrier handoff]
    // Reserve and dequeue under one lock. If another fiber owns this
    // capability, keep the child queued. Sampling the signal generation
    // before the lock covers a release racing the transition to wait.
    Capability cap = caps.get(f.capId);
    // boundlock70: a live boundary permit (another thread's stopped-world
    // snapshot-to-publish span) excludes new bound dispatch; the caller
    // waits on its signal generation and release signals it to retry.
    if (cap.dispatchingFiber != null || boundaryPermitBlocksLocked()) return null;
    if (directHandoff == f) {
      directHandoff = null;
    } else if (!cap.runq.remove(f)) {
      return null;
    }
    cap.dispatchingFiber = f;
    f.runQueueCap = -1;
    return f;
  }

  // See Note [Bound carrier handoff]. The caller holds the dispatch
  // marker through resumption, dispatch and publication.
  private int dispatchBoundOnce(Fiber f) {
    Capability c = caps.get(f.capId);
    String foreignFault = f.faultMessage();
    if (foreignFault != null) {
      boundForeignFaultSlow(c, f, foreignFault);
      return Abi.FAULT;
    }
    f.next = f.next == null ? Stop.frame(0, 0) : f.next;
    int st;
    try {
      st = Dispatcher.run(f);
    } catch (Exception e) {
      boundDispatchFaultSlow(f, e);
      return Abi.FAULT;
    }
    boundFinishSlow(c, f, st);
    // No boundary-pass service here: this carrier holds the dispatch
    // marker and is not the capability owner, so servicing would run a
    // census concurrently with the owner while the finalizer drain
    // refuses on the live marker. The owed pass is preserved for the
    // owner's next boundary (see tryAcquireBoundaryPermit).
    return st;
  }

  /** Foreign-fault arm for bound dispatch: {@link #runOneForeignFaultSlow} minus the owner inbox drain. */
  private void boundForeignFaultSlow(Capability c, Fiber f, String foreignFault) {
    // See Note [Heap-overflow exit] in runOneDispatchFaultSlow.
    boolean heapOverflow = f.heapOverflowFault();
    if (!heapOverflow) {
      System.err.println("ghc-jvm: fault: " + foreignFault);
    }
    exitStatus = heapOverflow ? Abi.EXIT_HEAP_OVERFLOW : Abi.EXIT_FAULT;
    recordRootStatus(f, Abi.FAULT);
    synchronized (RtsLock.LOCK) {
      publishDoneLocked(f);
      if (recordTrace) {
        trace.add("fault " + f.id);
      }
    }
    f.revertOwnedBlackholes();
    ackThrowers(f, "dead");
  }

  /** Dispatch-fault arm for bound dispatch: {@link #runOneDispatchFaultSlow} minus the owner inbox drain. */
  private void boundDispatchFaultSlow(Fiber f, Throwable e) {
    String msg = String.valueOf(e);
    // See Note [Heap-overflow exit] in runOneDispatchFaultSlow.
    boolean heapOverflow = e instanceof HeapOverflowExit;
    if (!heapOverflow) {
      System.err.println("ghc-jvm: fault: " + msg);
    }
    if (heapOverflow) {
      f.faultHeapOverflow(msg);
    } else {
      f.fault(msg);
    }
    exitStatus = heapOverflow ? Abi.EXIT_HEAP_OVERFLOW : Abi.EXIT_FAULT;
    recordRootStatus(f, Abi.FAULT);
    synchronized (RtsLock.LOCK) {
      publishDoneLocked(f);
      if (recordTrace) {
        trace.add("fault " + f.id);
      }
    }
    f.revertOwnedBlackholes();
    ackThrowers(f, "dead");
  }

  /**
   * Post-dispatch finish for bound dispatch: {@link #runOneFinishSlow}
   * verbatim minus the owner inbox drains and the YIELD/BLOCK boundary
   * pass service (see {@link #runBoundTask} gap note). The YIELD arm
   * requeues the bound fiber itself -- {@link #ready} would refuse it on
   * this foreign carrier -- under the same state checks as the fused
   * fast-path epilogue.
   */
  private void boundFinishSlow(Capability c, Fiber f, int st) {
    recordRootStatus(f, st);
    if (st == Abi.DONE || st == Abi.FAULT || st == Abi.EXIT_REQUEST) {
      boolean fastRt = fastRuntimeAtInit || isFastRuntime();
      if ((st == Abi.FAULT || st == Abi.EXIT_REQUEST) && fastRt) {
        f.revertOwnedBlackholes();
      }
      synchronized (RtsLock.LOCK) {
        publishDoneLocked(f);
        if (fastRt) {
          f.releaseDoneStorage();
        }
      }
    }
    if (st == Abi.YIELD) {
      synchronized (RtsLock.LOCK) {
        boolean refused = f.state == FiberState.DONE
            || f.state == FiberState.BLOCKED
            || f.waitToken != null;
        if (!refused) {
          enqueueLocked(f);
        }
        if (recordTrace) {
          trace.add(refused ? "ready-refuse-yield " + f.id : "yield " + f.id);
        }
      }
    } else if (st == Abi.BLOCK) {
      if (recordTrace) {
        synchronized (RtsLock.LOCK) {
          trace.add("block " + f.id);
        }
      }
    } else if (st == Abi.DONE) {
      synchronized (RtsLock.LOCK) {
        f.state = FiberState.DONE;
        bumpThreadCensusLocked();
        if (recordTrace) {
          trace.add("done " + f.id);
        }
      }
      ackThrowers(f, "dead");
      maybeRecycleCarrier(f);
    } else if (st == Abi.FAULT) {
      synchronized (RtsLock.LOCK) {
        f.state = FiberState.DONE;
        bumpThreadCensusLocked();
        if (recordTrace) {
          trace.add("fault " + f.id);
        }
      }
      f.revertOwnedBlackholes();
      ackThrowers(f, "dead");
    } else if (st == Abi.EXIT_REQUEST) {
      synchronized (RtsLock.LOCK) {
        f.state = FiberState.DONE;
        bumpThreadCensusLocked();
        if (recordTrace) {
          trace.add("exit-request " + f.id);
        }
      }
      f.revertOwnedBlackholes();
      ackThrowers(f, "dead");
    } else {
      if (recordTrace) {
        synchronized (RtsLock.LOCK) {
          trace.add("status " + st + " " + f.id);
        }
      }
    }
    // Note [Safe adjustor child settlement]: settlement already
    // happened under the lock in publishDoneLocked above.
  }

  /**
   * Take the stashed direct-handoff fiber, if any (See Note [B3 Direct
   * Handoff Slot]). The stashed fiber arrives off-queue ({@code
   * runQueueCap} already {@code -1}), exactly like a {@link
   * #takeNext} dequeue; the caller's existing fault/STM/dispatch checks
   * validate it uniformly (a faulted or STM-armed stash parks at the
   * run-queue head through the caller's normal restore and falls back
   * to the exact slow path). Caller holds {@link RtsLock#LOCK}.
   */
  private Fiber takeHandoffLocked() {
    Fiber h = directHandoff;
    directHandoff = null;
    return h;
  }

  /**
   * Wave 29I fast-path entry: empty check, tick bump, owner-activity
   * open, dequeue, and dispatch-marker record in ONE
   * {@link RtsLock#LOCK} section. Returns null (with depth and queue
   * exactly restored) when anything is non-trivial: empty queue (slow
   * path runs the full ingress), a raised inbox, pending migrations, a
   * faulted fiber, an armed STM resume, or an occupied dispatch record
   * (the slow path keeps the exact nested-refuse trace and behavior).
   * The tick cadence is preserved exactly: the bump happens only on the
   * success path, so every non-empty step increments once.
   *
   * <p>Wave 29S: returns the dequeued fiber directly (zero allocation).
   * The pooled owner activity is stashed in {@link
   * Capability#fastDispatchAct} for {@link #runFastDispatch} to consume
   * and clear — never a retained {@code Fiber} reference past dispatch
   * exit (INV-HEAP-002: only the activity, which holds no Haskell state,
   * is stashed, and it is cleared on every exit path).
   */
  private Fiber tryBeginFastDispatch(Capability c) {
    synchronized (RtsLock.LOCK) {
      // Wave 29P: the single-cap prologue skipped the bind; re-verify
      // ownership under the lock before dispatching (falls back to null,
      // i.e. the exact slow path, when the binding is gone).
      // w294-e03: opaque self-equality read (See Note [Single-Carrier
      // Opaque Identity Read] in RtsSwitchPoints): under
      // {@link RtsLock#LOCK} the opaque read is exact, and the volatile
      // load-acquire bought no ordering the monitor does not already
      // provide on this lock-held entry (INV-RTS-001/004).
      if (c.carrierOpaque() != Thread.currentThread()) {
        return null;
      }
      // See Note [B3 Handoff Visibility]: the stashed fiber counts as queued.
      if (directHandoff == null && c.runq.isEmpty()) {
        return null;
      }
      // w290-e04: decline checks BEFORE opening the owner activity and
      // before dequeueing. The inbox/migration legs previously ran after
      // {@code OwnerActivity.begin} (register + pooled-token rearm, then
      // markNormal/close to unwind: pure churn on every declined turn),
      // and the occupied-dispatch-record leg ran after the dequeue, so a
      // refused candidate paid a poll plus the cold restore requeue. All
      // three legs are read-only probes under this same
      // {@link RtsLock#LOCK} section, and {@code dispatchingFiber} is
      // written only by the owning carrier (the carrier check above pins
      // this thread as that carrier), so evaluating them first changes no
      // verdict: the slow path re-checks every leg under the lock exactly
      // as before, the tick still bumps only on the success path below,
      // and no activity is opened on a turn that never dispatches
      // (INV-RTS-001/002 safepoints and D-015 owner-activity protection
      // are unchanged -- a declined fast turn still runs the full slow
      // owner activity). Saves one begin/close pair per inbox-pending
      // turn and one dequeue/restore per occupied-record turn on
      // wake-heavy rings.
      if (c.hasPendingWork() || pendingMigrationCount != 0 || c.dispatchingFiber != null
          || boundaryPermitBlocksLocked()) {
        return null;
      }
      // Bound-carrier affinity (read-only peek under this same lock
      // section): a bound candidate queued for another carrier declines
      // the fast path untouched; the slow path's takeNext skips it in
      // place and finds the first eligible fiber instead.
      Fiber peek = directHandoff != null ? directHandoff : c.runq.peekFirst();
      if (peek != null && !eligibleOnCurrentCarrierLocked(peek)) {
        return null;
      }
      OwnerActivity act = OwnerActivity.begin(this, c);
      // See Note [B3 Direct Handoff Slot]: the stash is consumed before
      // the run queue (it was logically enqueued first); a faulted or
      // STM-armed stash takes the caller's normal restore below.
      Fiber f = takeHandoffLocked();
      if (f == null) {
        f = c.runq.pollFirst();
        // Mirror takeNext: the dequeued fiber is off-queue (keeps enqueueLocked
        // O(1) and block()/migration-commit observations identical to runOne).
        if (f != null) {
          f.runQueueCap = -1;
        }
      }
      // w294-e03: the occupied-record leg is gone from this refuse check:
      // the pre-check above already declined on {@code dispatchingFiber !=
      // null} under this same lock section, and nothing between the two
      // reads writes the field ({@code OwnerActivity.begin} registers
      // depth only; the dequeue touches the run queue), so the second
      // read could only repeat the first verdict on every dispatch.
      if (f == null
          || f.faultMessage() != null
          || f.stmResumeBody != null
          || f.stmResumeTrace != null) {
        // See Note [B3 Wake-Restore Budget]: the refused-candidate restore
        // (requeue head, flag heal, activity close) runs only off the hot
        // dispatch; it stays outlined so this hot entry keeps its budget.
        restoreFastDispatchCold(c, f, act);
        return null;
      }
      c.ingressTick++;
      c.dispatchingFiber = f;
      c.fastDispatchAct = act;
      return f;
    }
  }

  /**
   * Cold restore of {@link #tryBeginFastDispatch} (See Note [B3
   * Wake-Restore Budget]): a refused candidate (faulted or STM-armed) is
   * restored to the queue head untouched (same flag heal as the inline
   * shape) and the pooled activity closes. Caller holds {@link
   * RtsLock#LOCK}.
   */
  private void restoreFastDispatchCold(Capability c, Fiber f, OwnerActivity act) {
    if (f != null) {
      c.runq.addFirst(f);
      f.runQueueCap = c.id;
    }
    act.markNormal();
    act.close();
  }

  /**
   * Cold restore of {@link #tryChainNextLocked} (See Note [B3
   * Wake-Restore Budget]): a refused stash/poll candidate parks at the
   * queue head with its {@code runQueueCap} healed to the queue it sits
   * in. The heal is load-bearing for a refused stashed fiber (which
   * arrives off-queue with the flag cleared): without it a later {@code
   * enqueueLocked} would double-queue it. Same queue position as the
   * inline shape; the batch still ends (the caller closes the activity).
   * Caller holds {@link RtsLock#LOCK}.
   */
  private void restoreChainHeadCold(Capability c, Fiber cand) {
    cand.runQueueCap = c.id;
    c.runq.addFirst(cand);
  }

  /**
   * Wave 29I fused fast-path dispatch: runs the dequeued fiber outside the
   * lock and finishes BLOCK/YIELD in fused lock sections. Every other
   * outcome replicates the {@link #runOne} arms verbatim (terminal
   * pre-publish, drains, ack/revert, fault arm); only the Error escape
   * differs structurally (cleanup then rethrow, like runOne's
   * finally/abort pair).
   *
   * <p>Ordering mirrors runOne exactly: record-root-status, terminal
   * pre-publish, marker clear, shared drain (the D-014
   * dispatching-fiber guard in {@code applyThrowToMessage} must observe
   * the cleared marker, exactly as in runOne), status arms, fused
   * ready/close, then the weak-boundary service.
   *
   * <p>Wave 29S: the fiber arrives directly (zero-alloc entry) with its
   * pooled activity in {@link Capability#fastDispatchAct}, consumed and
   * cleared here on every exit path (INV-HEAP-002). The hot BLOCK/YIELD
   * turn with an empty inbox and no owed weak pass fuses marker clear,
   * root-status record, YIELD requeue, and activity close into ONE
   * {@link RtsLock#LOCK} section; the DONE leg fuses marker clear,
   * root-status record, pre-publish, and storage release into one.
   *
   * <p>Wave 29S v2: cold arms are outlined into {@link
   * #handleFastDispatchFault}, {@link #abortFastDispatch}, and {@link
   * #finishFastDispatchSlow} so this hot method stays well under
   * HotSpot's {@code FreqInlineSize} and inlines into
   * {@code stepCapability}. The pooled activity slot is consumed (nulled)
   * on entry, so EVERY exit path — normal, {@code Exception}, or {@code
   * Error} — retains nothing (entry clear dominates the old exit clear).
   */
  private boolean runFastDispatch(Capability c, Fiber f) {
    // Consume up front: clearing on entry covers normal, Exception, and
    // Error exits with no finally. The slot is carrier-private (written
    // by tryBeginFastDispatch on this carrier, read only here), so the
    // early clear is unobservable mid-dispatch.
    OwnerActivity act = c.fastDispatchAct;
    c.fastDispatchAct = null;
    f.next = f.next == null ? Stop.frame(0, 0) : f.next;
    final int st;
    try {
      st = Dispatcher.run(f);
    } catch (Exception e) {
      return handleFastDispatchFault(c, f, act, e);
    } catch (Throwable t) {
      abortFastDispatch(c, f, act);
      throw t;
    }
    // Hot straight-line BLOCK/YIELD fused single-lock epilogue: plain
    // BLOCK/YIELD return, empty inbox (no drain owed), and no weak pass
    // owed (both boundary services are proven no-ops then:
    // serviceYieldBoundaryPass returns null on !isPendingPass,
    // servicePassIfOwed likewise, so skipping them is unobservable).
    // Marker clear, root record, YIELD requeue, and activity close fuse
    // into ONE lock section; the marker is still cleared BEFORE any
    // later drain/apply, so D-014/ADR-0019 ordering holds bit-for-bit.
    if ((st == Abi.BLOCK || st == Abi.YIELD)
        && !c.hasPendingWork()
        && !Weak.isPendingPass()) {
      synchronized (RtsLock.LOCK) {
        if (c.dispatchingFiber == f) {
          c.dispatchingFiber = null;
          signalBoundCarriersLocked();
        }
        recordRootStatusLocked(f, st);
        // See Note [Fused Yield Requeue]: already under RtsLock.LOCK.
        traceYieldRefuseSlowLocked(f, st);
        act.markNormal();
        act.close();
      }
      return true;
    }
    // Any other outcome delegates to the outlined exact slow path.
    return finishFastDispatchSlow(c, f, act, st);
  }

  /**
   * Wave 29U: chained single-lock fast dispatch batch. Runs up to {@code
   * maxSteps} hops without returning to the driver: each {@link Abi#BLOCK} /
   * {@link Abi#YIELD} turn with an empty inbox and no owed weak pass chains
   * directly to the next ready fiber under the SAME {@link RtsLock#LOCK}
   * section that closed the previous hop, saving one lock enter/exit, one
   * {@link OwnerActivity} close/begin pair, and one driver round-trip per
   * hop. Any other outcome (terminal statuses, faults, escaping {@link
   * Error}) ends the batch through the exact {@link #runFastDispatch} arms.
   *
   * <p>Guards mirror {@link #stepCapability} exactly: single-step fallback
   * on the first non-trivial shape (production fast runtime only, untraced,
   * single capability, off-cadence tick, no due timers, no owed weak pass).
   * The chain additionally stops at {@code maxSteps} (so {@code steps + ran
   * <= stepCap} always holds for the {@link Main} driver), on {@link
   * #stopped}, on a published {@link #exitRequest}, when a {@code
   * stopOnRootDone} root reaches {@link FiberState#DONE}, on a pending
   * migration, and at the exact 64-tick ingress cadence boundary (so the
   * periodic ingress still runs on its tick).
   *
   * @return the number of fibers dispatched ({@code 0} when nothing ran)
   */
  int stepCapabilityBatch(int capId, Fiber root, boolean stopOnRootDone, int maxSteps) {
    if (maxSteps <= 0 || stopped) {
      return 0;
    }
    // See Note [Scheduler Fast-Runtime Single Probe]: the construction flag
    // short-circuits the property-table probe on the batch entry gate.
    // Cheapest-first gate order (same discipline as the direct-wake gates):
    // pure-OR short-circuit, so a declined structural leg (single step,
    // tracing, multi-cap) skips the two synchronized property-table probes
    // in the profile leg. Verdict-identical: all legs are pure reads.
    if (maxSteps == 1 || recordTrace || !singleCap || !(fastRuntimeAtInit || isFastRuntime())) {
      return stepCapability(capId) ? 1 : 0;
    }
    if (capId != 0) {
      // Single-cap batch only: any other id takes the exact slow path,
      // which rejects it exactly like stepCapability does.
      return stepCapability(capId) ? 1 : 0;
    }
    Capability c = caps.get(0);
    Thread self = Thread.currentThread();
    // w294-e03: opaque self-equality carrier leg (see the
    // {@code singleCapOwned} proof in {@link #stepCapability}): this gate
    // only selects the batch fast path, and every decline or false entry
    // lands on the exact slow step, whose lock-held checks decide
    // ownership. Saves the volatile load-acquire per batch entry.
    if (c.carrierOpaque() != self
        || c.dispatchingFiber != null
        || c.hasPendingWork()
        || (timers != null && timers.hasDueFast())
        || TimeoutOps.hasDueFast(timeoutQueue)
        || Weak.isPendingPass()) {
      return stepCapability(capId) ? 1 : 0;
    }
    // See Note [Fused Cadence Ingress]: the boundary takes the outlined
    // ingress-then-chain path (kept out of line so this entry stays within
    // its bytecode budget for C2 inlining); the cadence phase is unchanged.
    if (((c.ingressTick + 1) & 63) == 1) {
      return stepBoundaryBatch(capId, c, self, root, stopOnRootDone, maxSteps);
    }
    Fiber f = tryBeginFastDispatch(c);
    if (f == null) {
      return stepCapability(capId) ? 1 : 0;
    }
    return enterChainedBatch(c, f, self, root, stopOnRootDone, maxSteps);
  }

  /**
   * Note [Fused Cadence Ingress]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The 64-tick ingress cadence is a schedule, not a dispatch shape: the
   * slow path runs pollIngress() at the boundary and then dispatches one
   * fiber through the full slow machinery (extra lock sections, drains,
   * slow finish, errno rebind). When the queue is non-empty and the state
   * is otherwise quiet, this outlined path runs that same ingress inline —
   * same call, same context (no lock held, no owner activity open, owning
   * carrier verified by the caller) — and, if it raised nothing, enters the
   * fused batch instead of round-tripping through the slow step. The tick
   * advance the slow path performs in its cadence check rides on
   * tryBeginFastDispatch below, so the cadence phase is identical; any
   * ingress effect (timer fire, NIO post, weak pass) re-verified below
   * falls through to the exact slow path. An empty queue keeps the exact
   * slow path, so idle and deadlock behavior is bit-identical (the
   * lock-free isEmpty peek below is only a path choice: a stale read in
   * either direction still lands on a correct path). Kept out of line so
   * stepCapabilityBatch stays within its bytecode budget for C2 inlining.
   * Zero benchmark, symbol, or workload names on this path (INV-QUAL-006).
   */
  private int stepBoundaryBatch(int capId, Capability c, Thread self, Fiber root,
      boolean stopOnRootDone, int maxSteps) {
    // See Note [B3 Handoff Visibility]: the stashed fiber counts as queued.
    if (directHandoff == null && c.runq.isEmpty()) {
      return stepCapability(capId) ? 1 : 0;
    }
    pollIngress();
    fusedCadenceIngress++;
    if (c.hasPendingWork()
        || (timers != null && timers.hasDueFast())
        || TimeoutOps.hasDueFast(timeoutQueue)
        || Weak.isPendingPass()) {
      return stepCapability(capId) ? 1 : 0;
    }
    Fiber f = tryBeginFastDispatch(c);
    if (f == null) {
      return stepCapability(capId) ? 1 : 0;
    }
    return enterChainedBatch(c, f, self, root, stopOnRootDone, maxSteps);
  }

  /**
   * Shared batch-enter tail (D-128 + Slot 7D): each dispatched batch
   * invalidates the retained set, pins the carrier errno cell once per
   * batch (one stripe probe per batch instead of two per hop), and restores
   * the previous binding on every exit path including Error rethrow.
   */
  private int enterChainedBatch(Capability c, Fiber f, Thread self, Fiber root,
      boolean stopOnRootDone, int maxSteps) {
    // D-128: each dispatched batch invalidates the retained set.
    lastCensusRetained = null;
    Object errnoPin = DeviceErrno.pinCarrierCell();
    Fiber errnoPrev = DeviceErrno.pinnedGetBound(errnoPin);
    try {
      return runFastDispatchBatch(c, f, self, root, stopOnRootDone, maxSteps, errnoPin);
    } finally {
      DeviceErrno.pinnedSetBound(errnoPin, errnoPrev);
    }
  }

  /**
   * Wave 29U: the chained fast dispatch loop. The pooled activity is
   * consumed (nulled) on entry, so EVERY exit path — normal, {@code
   * Exception}, or {@code Error} — retains nothing (INV-HEAP-002). Kept
   * small enough to stay well under HotSpot's {@code FreqInlineSize}: the
   * chain-eligibility probe lives in {@link #tryChainNextLocked}.
   *
   * <p>Slot 7D: each hop dispatches through {@link Dispatcher#runChained}
   * (no per-hop errno bracket: the caller pinned the carrier cell once per
   * batch and restores the pre-batch binding once after). {@code errnoPin}
   * is that pin: the hop publishes its fiber with one store before
   * dispatching.
   */
  private int runFastDispatchBatch(
      Capability c, Fiber f, Thread self, Fiber root, boolean stopOnRootDone, int maxSteps,
      Object errnoPin) {
    OwnerActivity act = c.fastDispatchAct;
    c.fastDispatchAct = null;
    int ran = 0;
    for (;;) {
      f.next = f.next == null ? Stop.frame(0, 0) : f.next;
      final int st;
      try {
        // Slot 7D: one store publishes the hop's fiber (the pin above paid
        // the single stripe probe for the whole batch). Between hops the
        // bound names the last-run fiber; no mid-batch reader observes it
        // (the epilogue below touches only scheduler bookkeeping), and the
        // caller restores errnoPrev on every batch exit.
        DeviceErrno.pinnedSetBound(errnoPin, f);
        st = Dispatcher.runChained(f, c);
      } catch (Exception e) {
        handleFastDispatchFault(c, f, act, e);
        return ran + 1;
      } catch (Throwable t) {
        abortFastDispatch(c, f, act);
        throw t;
      }
      if ((st == Abi.BLOCK || st == Abi.YIELD)
          && !c.hasPendingWork()
          && !Weak.isPendingPass()) {
        ran++;
        Fiber next;
        synchronized (RtsLock.LOCK) {
          if (c.dispatchingFiber == f) {
            c.dispatchingFiber = null;
            signalBoundCarriersLocked();
          }
          recordRootStatusLocked(f, st);
          // See Note [Fused Yield Requeue]: already under RtsLock.LOCK.
          traceYieldRefuseSlowLocked(f, st);
          next = tryChainNextLocked(c, self, root, stopOnRootDone, ran, maxSteps);
          if (next == null) {
            act.markNormal();
            act.close();
            return ran;
          }
        }
        // D-128: each dispatched step invalidates the retained set. The store
        // is conditional so the steady state (already null from batch entry)
        // pays a volatile read instead of a volatile store; the end value is
        // identical in every interleaving (a concurrent publisher either wins
        // before the read, and is observed, or after it, exactly as with an
        // unconditional store racing that publisher).
        if (lastCensusRetained != null) {
          lastCensusRetained = null;
        }
        f = next;
        continue;
      }
      // Wave 29V: fused single-lock DONE chain. Batch entry already
      // established the fast runtime (like the BLOCK/YIELD chain above,
      // which never re-probes it per hop); the helper filters the rest and
      // either chains under the same lock section, ends the batch, or runs
      // the exact slow finish for waiters/late async/fresh inbox.
      if (st == Abi.DONE) {
        ran++;
        f = finishDoneAndChain(c, f, act, self, root, stopOnRootDone, ran, maxSteps);
        if (f == null) {
          return ran;
        }
        continue;
      }
      finishFastDispatchSlow(c, f, act, st);
      return ran + 1;
    }
  }

  /**
   * Wave 29V: fused single-lock DONE finish for {@link #runFastDispatchBatch}.
   * The batch calls this for every {@code Abi.DONE} hop (the fast runtime is
   * established once at batch entry). Publishes DONE and chains to the next
   * ready fiber under ONE {@link RtsLock#LOCK} section; a drained queue or a
   * stop ends the batch under that same section; waiters, late async, or a
   * fresh inbox run the exact slow finish outside the fused section.
   *
   * <p>Async and waiter state is re-verified under the lock: async may have
   * arrived between the batch probe and this section, and waiter parks index
   * under {@link RtsLock#LOCK}. Parked {@code throwTo} senders are never
   * dropped. D-014 holds (the marker clears before any later drain), Goal
   * 0024 D1 holds (root status records before publish, exactly as in runOne),
   * and DONE needs no weak-boundary service on any profile.
   *
   * @return the next fiber to dispatch (the activity stays open and D-128 is
   *     already observed), or {@code null} when the batch ends — either
   *     cleanly (the activity is closed here) or through the exact slow
   *     finish, which also closes the activity
   */
  private Fiber finishDoneAndChain(
      Capability c, Fiber f, OwnerActivity act, Thread self,
      Fiber root, boolean stopOnRootDone, int ran, int maxSteps) {
    // See Note [Scheduler Fast-Runtime Single Probe]: one profile probe per
    // DONE turn, sampled before the lock (mid-JVM toggles land on the next
    // turn at the latest, matching the Wave 29AS granularity) and shared by
    // the release below.
    boolean fastRt = fastRuntimeAtInit || isFastRuntime();
    // Fast-path filters (unconstrained size here): only a quiescent DONE
    // takes the fused chain; anything else needs the exact slow finish.
    // The async legs live only in the in-lock re-verification below: the
    // pre-lock hint keeps the inbox/weak legs, because needSlow re-checks
    // the async legs under the lock (needSlow = !fused || async || ... is
    // identical either way), while async may still arrive between the hint
    // and the section and the waiter/index legs must observe it there.
    boolean fused = !c.hasPendingWork() && !Weak.isPendingPass();
    Fiber next = null;
    boolean needSlow;
    synchronized (RtsLock.LOCK) {
      if (c.dispatchingFiber == f) {
        c.dispatchingFiber = null;
        signalBoundCarriersLocked();
      }
      // Goal 0024 D1: raw root status before publish, exactly as in runOne.
      recordRootStatusLocked(f, Abi.DONE);
      // Single publish (publishDoneLocked sets DONE and bumps the census);
      // storage release mirrors the slow pre-publish, and the deferred token
      // is dropped exactly as the slow death drain does.
      publishDoneLocked(f);
      if (fastRt) {
        f.releaseDoneStorage();
      }
      f.deferredLostToken = null;
      needSlow = !fused
          || f.deferredAsync != null
          || f.hasPendingAsync()
          || (!throwToWaitIndex.isEmpty() && throwToWaitIndex.hasWaiters(f))
          || c.hasPendingWork();
      if (!needSlow) {
        // Default-mode harness still observes the death event on the fused
        // path (a guarded no-op record in fast runtime).
        if (f.asyncHarness != null && !AsyncHarness.isFastRuntime()) {
          f.asyncHarness.noteDeath(f);
        }
        // Slice G: fused DONE is quiescent by construction (no waiters,
        // no pending, no inbox); pool the shell before chaining on.
        maybeRecycleCarrier(f);
        next = tryChainNextLocked(c, self, root, stopOnRootDone, ran, maxSteps);
        if (next != null) {
          // D-128: the chained hop invalidates the retained set.
          lastCensusRetained = null;
          return next;
        }
        act.markNormal();
        act.close();
        return null;
      }
    }
    // Waiters, late async, or a fresh inbox: the exact slow finish outside
    // the fused section (D-014: the marker already cleared above). The slow
    // re-publish is idempotent, and its ack/conditional-drain plus activity
    // close match the pre-29V DONE shape exactly.
    finishFastDispatchSlow(c, f, act, Abi.DONE);
    return null;
  }

  /**
   * Wave 29U: chain-eligibility probe for {@link #runFastDispatchBatch}.
   * Caller holds {@link RtsLock#LOCK}; the fused epilogue and the next
   * dequeue stay one atomic section. Returns the next fiber with its tick
   * bumped and dispatch marker recorded (mirroring {@link
   * #tryBeginFastDispatch}), or null to end the batch. A refused candidate
   * (faulted or STM-armed) is restored to the queue head untouched.
   */
  private Fiber tryChainNextLocked(
      Capability c, Thread self, Fiber root, boolean stopOnRootDone, int ran, int maxSteps) {
    // w290-e04: cheapest/most-discriminating legs first. The empty-queue
    // leg now runs before the timer/timeout/weak due probes: every leg is
    // a pure read under this same {@link RtsLock#LOCK} section (no leg
    // mutates state or observes another leg's effects), so the disjunction
    // verdict is order-independent, while the drained-queue shape -- the
    // batch-ending hop on every ring burst -- previously paid all three
    // due probes ({@code System.nanoTime()} in the REAL timer probe
    // included) before reaching the leg that ends the batch. The
    // cadence/carrier/inbox legs stay ahead of it exactly as before.
    if (ran >= maxSteps
        || stopped
        || exitRequest != null
        || (stopOnRootDone && root != null && root.state == FiberState.DONE)
        || !singleCap
        // Opaque carrier leg (See Note [Single-Carrier Opaque Identity
        // Read] in RtsSwitchPoints): self-equality only, verdict-identical.
        || c.carrierOpaque() != self
        || c.dispatchingFiber != null
        || boundaryPermitBlocksLocked()
        || c.hasPendingWork()
        || pendingMigrationCount != 0
        || ((c.ingressTick + 1) & 63) == 1
        // See Note [B3 Handoff Visibility]: the stashed fiber counts as queued.
        || (directHandoff == null && c.runq.isEmpty())
        || (timers != null && timers.hasDueFast())
        || TimeoutOps.hasDueFast(timeoutQueue)
        || Weak.isPendingPass()) {
      return null;
    }
    // See Note [B3 Direct Handoff Slot]: the stash is consumed before the
    // run queue (it was logically enqueued first); the existing fault/STM
    // checks below validate it uniformly.
    // Bound-carrier affinity (read-only peek; caller holds RtsLock): a
    // bound candidate for another carrier ends the batch untouched --
    // never dequeued here; the next slow-path step skips it in place.
    Fiber peek = directHandoff != null ? directHandoff : c.runq.peekFirst();
    if (peek != null && !eligibleOnCurrentCarrierLocked(peek)) {
      return null;
    }
    Fiber cand = takeHandoffLocked();
    if (cand == null) {
      cand = c.runq.pollFirst();
      if (cand == null) {
        return null;
      }
    }
    if (cand.faultMessage() == null
        && cand.stmResumeBody == null
        && cand.stmResumeTrace == null) {
      cand.runQueueCap = -1;
      c.ingressTick++;
      c.dispatchingFiber = cand;
      return cand;
    }
    // See Note [B3 Wake-Restore Budget]: the refused candidate parks at the
    // head with its flag healed (a stashed fiber arrives off-queue); the
    // batch still ends exactly as before.
    restoreChainHeadCold(c, cand);
    return null;
  }

  /**
   * Wave 29S v2 outlined fault arm of {@link #runFastDispatch}: the exact
   * runOne carrier-loop fault arm (fault publish, revert, ack, drain with
   * f already DONE), with the marker cleared first (as before) and the
   * normal/abort close owned here. {@code st} never assigned on this
   * path, so no YIELD ready is owed — the original outer finally saw
   * {@code st == CONTINUE} and skipped it too.
   */
  private boolean handleFastDispatchFault(Capability c, Fiber f, OwnerActivity act, Exception e) {
    boolean runNormal = false;
    try {
      markDispatchEnd(c, f);
      String msg = String.valueOf(e);
      // See Note [Heap-overflow exit] in runOneDispatchFaultSlow.
      boolean heapOverflow = e instanceof HeapOverflowExit;
      if (!heapOverflow) {
        System.err.println("ghc-jvm: fault: " + msg);
      }
      if (heapOverflow) {
        f.faultHeapOverflow(msg);
      } else {
        f.fault(msg);
      }
      exitStatus = heapOverflow ? Abi.EXIT_HEAP_OVERFLOW : Abi.EXIT_FAULT;
      recordRootStatus(f, Abi.FAULT);
      synchronized (RtsLock.LOCK) {
        publishDoneLocked(f);
        if (recordTrace) {
          trace.add("fault " + f.id);
        }
      }
      f.revertOwnedBlackholes();
      ackThrowers(f, "dead");
      drainOwnerInbox(c);
      runNormal = true;
      return true;
    } finally {
      synchronized (RtsLock.LOCK) {
        markDispatchEnd(c, f);
        if (runNormal) {
          act.markNormal();
        }
        act.close();
      }
    }
  }

  /**
   * Wave 29S v2 outlined {@code Error} escape of {@link #runFastDispatch}:
   * the original outer-finally abort shape (marker clear, abort close
   * without markNormal, rethrow). The activity slot is already consumed
   * (nulled on entry), so nothing is retained.
   */
  private void abortFastDispatch(Capability c, Fiber f, OwnerActivity act) {
    markDispatchEnd(c, f);
    synchronized (RtsLock.LOCK) {
      // Note [Safe adjustor child settlement]: capture+post an
      // adjustor child on the Error abort path too (see runOne).
      if (adjustorSettles.containsKey(f)) {
        f.fault("REFUSED: requestAdjustor callback host error");
        publishDoneLocked(f);
      }
      act.close();
    }
  }

  /**
   * Wave B3 (C2 {@code FreqInlineSize} audit): terminal pre-publish half
   * of {@link #finishFastDispatchSlow}, out of line. Verbatim order: the
   * D-014 terminal pre-publish under the lock BEFORE the drain, with the
   * D-101/D-170 revert-before-release ordering (the revert stays between
   * the root record and the publish exactly as before), then the
   * pre-publish plus storage release in ONE lock section. The caller
   * already recorded the raw root status and shares its single profile
   * probe ({@code fastRt}) with this leg.
   */
  private void finishPrepublishTerminal(Fiber f, int st, boolean fastRt) {
    // D-014 terminal pre-publish under the lock BEFORE the drain,
    // with the D-101/D-170 revert-before-release ordering. The
    // revert stays between root record and publish exactly as before.
    if ((st == Abi.FAULT || st == Abi.EXIT_REQUEST) && fastRt) {
      f.revertOwnedBlackholes();
    }
    // Pre-publish plus storage release in ONE lock section
    // (publishDoneLocked already sets DONE and bumps the census).
    synchronized (RtsLock.LOCK) {
      publishDoneLocked(f);
      if (fastRt) {
        f.releaseDoneStorage();
      }
    }
  }

  /**
   * Wave B3 (C2 {@code FreqInlineSize} audit): terminal-arms half of
   * {@link #finishFastDispatchSlow}, out of line. Verbatim order: the
   * Wave 29V distinguishing work per terminal status — revert
   * (D-101/D-170, required on every profile for FAULT/EXIT_REQUEST),
   * the waiter/pending death drain, the post-ack drain only when the
   * ack actually raised the inbox, and the Slice G carrier recycle on
   * DONE — after the caller's shared same-tick drain. The terminal
   * pre-publish above already set DONE and bumped the census exactly
   * once, so these arms keep only that distinguishing work.
   */
  private void finishTerminalArms(Capability c, Fiber f, int st) {
    if (st == Abi.DONE) {
      ackThrowers(f, "dead");
      if (c.hasPendingWork()) {
        drainOwnerInbox(c);
      }
      // Slice G: the death drain above leaves the shell quiescent.
      maybeRecycleCarrier(f);
    } else if (st == Abi.FAULT) {
      f.revertOwnedBlackholes();
      ackThrowers(f, "dead");
      if (c.hasPendingWork()) {
        drainOwnerInbox(c);
      }
    } else if (st == Abi.EXIT_REQUEST) {
      f.revertOwnedBlackholes();
      ackThrowers(f, "dead");
      if (c.hasPendingWork()) {
        drainOwnerInbox(c);
      }
    }
  }

  /**
   * Wave 29S v2 outlined non-fused path of {@link #runFastDispatch}: the
   * exact pre-existing ordering (marker clear, then Goal 0024 D1 root
   * record, both before any drain or boundary service), terminal
   * pre-publish with D-101/D-170 revert-before-release, the shared
   * same-tick drain, the DONE/FAULT/EXIT_REQUEST arms, the weak-boundary
   * service, and the exact original outer-finally finish (YIELD ready
   * plus normal/abort close in ONE lock section). The terminal halves
   * now delegate to {@link #finishPrepublishTerminal} and {@link
   * #finishTerminalArms} (Wave B3 budget outline, verbatim order).
   */
  private boolean finishFastDispatchSlow(Capability c, Fiber f, OwnerActivity act, int st) {
    boolean runNormal = false;
    // See Note [Scheduler Fast-Runtime Single Probe]: one profile probe per
    // slow finish; the revert and release arms below share the local.
    boolean fastRt = fastRuntimeAtInit || isFastRuntime();
    try {
      markDispatchEnd(c, f);
      // Goal 0024 D1: record the raw root status BEFORE any drain.
      recordRootStatus(f, st);
      if (st == Abi.DONE || st == Abi.FAULT || st == Abi.EXIT_REQUEST) {
        finishPrepublishTerminal(f, st, fastRt);
      }
      // Shared drain (same-tick semantics as runOne): apply completions
      // posted during the dispatch; the marker is already cleared, so
      // the drain's throwTo guard behaves exactly as in runOne. Skipped
      // only when the volatile shows nothing arrived (a straggler is
      // drained at the next step, as in the slow path).
      if (c.hasPendingWork()) {
        drainOwnerInbox(c);
      }
      // Wave 29V: the terminal pre-publish above already sets DONE (via
      // publishDoneLocked) and bumps the census exactly once, so these arms
      // keep only their distinguishing work (see finishTerminalArms).
      finishTerminalArms(c, f, st);
      if (st == Abi.YIELD) {
        serviceYieldBoundaryPass(c, f);
      } else if (st == Abi.BLOCK) {
        serviceBlockBoundaryPass(f);
      }
      runNormal = true;
      return true;
    } finally {
      // Non-fused finish: YIELD ready plus normal/abort close in ONE lock
      // section (the reentrant ready/close calls never release it
      // between ops). markDispatchEnd is idempotent (already cleared
      // above) and keeps the fused op set complete.
      synchronized (RtsLock.LOCK) {
        if (st == Abi.YIELD) {
          // See Note [Fused Yield Requeue]: already under RtsLock.LOCK.
          if (!readyLocked(f)) {
            if (recordTrace) {
              trace.add("ready-refuse-yield " + f.id);
            }
          }
        }
        markDispatchEnd(c, f);
        if (runNormal) {
          act.markNormal();
        }
        act.close();
      }
    }
  }

  /**
   * Run one runnable fiber on {@code capId} only (Addition A / O2R-10 / O2T-D2).
   * Binds the current thread as carrier for the capability <em>loop</em> and
   * leaves the binding in place after return (unbind via {@link #unbindCarrier(int)}
   * when the loop stops — OT-2). Releases any other capability this thread still
   * holds before binding. Do not call concurrently for the same {@code capId}.
   * Sequences the same phases as {@link #step()}.
   *
   * @return true if a fiber was dispatched or a pending STM retry reblocked
   */
  public boolean stepCapability(int capId) {
    if (stopped) {
      return false;
    }
    if (capId < 0 || capId >= caps.size()) {
      throw new IllegalArgumentException("capId");
    }
    Capability c = caps.get(capId);
    Thread self = Thread.currentThread();
    // Wave 29P: lock-free single-cap prologue. When this thread already owns
    // the only capability and no dispatch is live, all three ownership probes
    // below are no-ops by construction and are skipped:
    // - carrierDispatchesOnAnyCap would return false (the single cap shows
    //   carrier == self with dispatchingFiber == null);
    // - unbindOtherCaps has no other cap to release (size == 1);
    // - bindCarrier is idempotent when carrier == self.
    // Safety: O2T-D1 (casBind) hard-faults any second live carrier, and only
    // the owning carrier writes dispatchingFiber, so c.carrier == self pins
    // both reads (a dead-carrier steal needs !isAlive, impossible for self).
    // tryBeginFastDispatch and the slow path still re-check c.carrier == self
    // and dispatchingFiber under RtsLock.LOCK before dispatching.
    // w294-e03: opaque self-equality read for the carrier leg (See Note
    // [Single-Carrier Opaque Identity Read] in {@link RtsSwitchPoints}).
    // This prologue is optimization-only: a stale false positive merely
    // attempts the fast entry, whose lock-held carrier re-check in
    // {@link #tryBeginFastDispatch} declines to the exact slow path, and
    // bindCarrier's CAS still hard-faults a second live carrier
    // (O2T-D1); a stale false negative runs the full bind prologue below.
    // No ownership verdict is decided here (INV-RTS-001/004).
    boolean singleCapOwned =
        singleCap && c.carrierOpaque() == self && c.dispatchingFiber == null;
    // D-014: refuse an unsupported recursive carrier run before it can
    // unbind the outer capability. Queues and bindings stay untouched.
    if (!singleCapOwned && carrierDispatchesOnAnyCap(self)) {
      traceStepCapabilityRefuseSlow(capId);
      return false;
    }
    if (!singleCapOwned) {
      unbindOtherCaps(c, self);
      bindCarrier(capId);
    }
    // Wave 10: apply already-posted owner wakes BEFORE deciding the run
    // queue is empty, so a putMVar#/throwTo wake sitting in c.inbox becomes
    // runnable without an unconditional pollIngress() -> NioWait selectNow()
    // kernel syscall. Owner-activity protection, recursive-carrier refusal
    // (above), migration ownership, exact-token wakes, and owner cleanup
    // all live in the drain/apply path, unchanged.
    if (c.hasPendingWork()) {
      drainOwnerInbox(c);
    }
    // Wave 29I fused fast path: production profile, off-cadence tick,
    // no timers due, no tracing, and no owed weak pass collapse the
    // empty-check, tick bump, activity open, dequeue, and marker record
    // into one lock section (see tryBeginFastDispatch). Any non-trivial
    // shape returns null and runs the exact slow path below.
    //
    // Wave 29AS/29AV + w263b-02: single fast-runtime observation per step,
    // now committed — fastRuntimeAtInit is always armed and isFastRuntime()
    // folds to true, so the hot BLOCK/wake/dequeue turn — the woken peer
    // already sits on this capability's local runq head via the fused
    // direct-wake enqueue, with no cross-capability steal probe and no
    // carrier park/unpark churn on this path — pays zero property-table
    // locks per step, in production and in tests alike.
    boolean fastRt = fastRuntimeAtInit || isFastRuntime();
    if (fastRt
        && !recordTrace
        && ((c.ingressTick + 1) & 63) != 1
        && (timers == null || !timers.hasDueFast())
        && !TimeoutOps.hasDueFast(timeoutQueue)
        && !Weak.isPendingPass()) {
      Fiber fast = tryBeginFastDispatch(c);
      if (fast != null) {
        // D-128 (slow-path order): a step invalidates the retained set.
        lastCensusRetained = null;
        return runFastDispatch(c, fast);
      }
    }
    return stepCapabilitySlow(capId, c, self, fastRt);
  }

  /**
   * Wave B3 (C2 {@code FreqInlineSize} audit): cold recursive-carrier refusal
   * trace of {@link #stepCapability}, out of line so the hot entry keeps zero
   * {@code invokedynamic} string concatenation. Verbatim: the {@code
   * recordTrace} gate, the {@link RtsLock#LOCK} section, and the trace line.
   */
  private void traceStepCapabilityRefuseSlow(int capId) {
    if (recordTrace) {
      synchronized (RtsLock.LOCK) {
        trace.add("recursive-carrier-refuse stepCapability cap=" + capId);
      }
    }
  }

  /**
   * Wave B3 (C2 {@code FreqInlineSize} audit): cold fused yield-refuse trace
   * shared by {@link #runFastDispatch} and {@link #runFastDispatchBatch}, out
   * of line so both hot dispatch loops keep zero {@code invokedynamic} string
   * concatenation. Verbatim: the {@code YIELD} / {@code readyLocked} / {@code
   * recordTrace} gate and the trace line. Caller holds {@link RtsLock#LOCK}.
   */
  private void traceYieldRefuseSlowLocked(Fiber f, int st) {
    if (st == Abi.YIELD && !readyLocked(f) && recordTrace) {
      trace.add("ready-refuse-yield " + f.id);
    }
  }

  /**
   * Wave B3 (C2 {@code FreqInlineSize} audit): cold slow-path body of
   * {@link #stepCapability}, out of line so the hot entry (guards, bind,
   * fast-runtime gate, fused {@link #tryBeginFastDispatch} attempt) stays
   * well under HotSpot's inline budget and inlines into driver loops.
   * Verbatim order: re-bind check, empty check, ingress cadence, owner
   * activity spanning drain, dequeue ({@link #takeNext}, which observes
   * the direct-handoff slot first), STM resume, and dispatch. The fast
   * path above already handled the fused shapes; this leg runs only when
   * it declined. Zero benchmark, symbol, or workload names on this path
   * (INV-QUAL-006).
   */
  private boolean stepCapabilitySlow(int capId, Capability c, Thread self, boolean fastRt) {
    boolean runqEmpty;
    synchronized (RtsLock.LOCK) {
      // Wave 29P: the single-cap prologue skipped the bind; re-verify
      // ownership under this lock section. A lost binding restores the full
      // bind sequence instead of dispatching unowned (unreachable while the
      // carrier thread is alive — O2T-D1 — but enforced, not assumed).
      if (c.carrier != self) {
        unbindOtherCaps(c, self);
        bindCarrier(capId);
      }
      // See Note [B3 Handoff Visibility]: the stashed fiber counts as
      // queued, so a stashed fiber never pays a spurious ingress poll.
      runqEmpty = directHandoff == null && c.runq.isEmpty();
    }
    if (runqEmpty) {
      // Genuine idle: full ingress (timers + NIO) before the idle return,
      // so timers, NIO readiness, signals, and throwTo can never starve.
      pollIngress();
    } else if (!fastRt || ((c.ingressTick++ & 63) == 0)) {
      pollIngress();
    } else {
      if (timers != null) {
        timers.fireDue();
      }
      // Wave 29AZ: armed System.Timeout entries share the timer cadence.
      TimeoutOps.fireDue(timeoutQueue);
    }
    // D-015: one owner activity spans drain, dequeue, STM resume, runOne,
    // and status/ack/cleanup — no unowned dequeue gap.
    OwnerActivity act = beginOwnerActivity(c);
    boolean worked = false;
    try {
      // Named drain: before the next dispatch. w289-e04: in the fast
      // runtime a clear inboxPending flag means the queue is empty
      // modulo an in-flight post (see Capability.drainInbox), so the
      // unconditional cadence drain skips its queue poll; the non-fast
      // path keeps the exact poll.
      if (!fastRt || c.hasPendingWork()) {
        drainOwnerInbox(c);
      }
      Fiber f = takeNext(c);
      if (f != null) {
        worked = stepCapabilityServe(c, f);
      }
      act.markNormal();
    } finally {
      act.close();
    }
    return worked;
  }

  /**
   * Wave B3 (C2 {@code FreqInlineSize} audit): dispatch-serve half of
   * {@link #stepCapabilitySlow}, out of line. Verbatim order: the D-128
   * retained-set invalidation, the traced run line, the STM resume arm
   * (RETRY reblocks, COMMITTED/ABORTED/CONFLICT requeues, anything else
   * dispatches through {@link #runOne}). Returns true (the caller
   * observed a fiber). Zero benchmark, symbol, or workload names on
   * this path (INV-QUAL-006).
   */
  private boolean stepCapabilityServe(Capability c, Fiber f) {
    // D-128: stepping a fiber invalidates the retained set (a fiber
    // may drop its reference before blocking); the idle path
    // re-collects fresh.
    lastCensusRetained = null;
    if (recordTrace) {
      synchronized (RtsLock.LOCK) {
        trace.add("run " + f.id + " cap=" + c.id);
      }
    }
    StmTxn.Outcome resumed = resumeStm(f);
    if (resumed == StmTxn.Outcome.RETRY) {
      if (recordTrace) {
        synchronized (RtsLock.LOCK) {
          trace.add("block " + f.id);
        }
      }
    } else if (resumed == StmTxn.Outcome.COMMITTED
        || resumed == StmTxn.Outcome.ABORTED
        || resumed == StmTxn.Outcome.CONFLICT) {
      if (!ready(f)) {
        if (recordTrace) {
          synchronized (RtsLock.LOCK) {
            trace.add("ready-refuse-stm " + f.id);
          }
        }
      }
    } else {
      runOne(c, f);
    }
    return true;
  }

  /**
   * Run one runnable fiber to its next scheduler status (round-robin over
   * capabilities). Returns false when every run queue is empty.
   *
   * <p>Owner-step phases (task item 8 / WE-17): {@link #pollIngress},
   * {@link #drainOwnerInbox}, {@link #takeNext}, {@link #resumeStm},
   * {@link #runOne}. Production {@code step} is the primary caller.
   *
   * <p>O2T-D2: binding stays across successful steps on the same capability;
   * empty caps unbind before the RR continues; other caps held by this thread
   * are released before binding the next. A later {@code step()} from a
   * different live thread while this one remains bound faults (OT-5).
   */
  public boolean step() {
    if (stopped) {
      return false;
    }
    // Note [Safe adjustor child settlement]: captures settle under
    // the publication lock on every dispatch path and post to the
    // caller's inbox, which the owner drains below before any
    // empty-queue verdict — no entry drain is needed here.
    // w291-e03: capture the carrier once for the D-014 probe and the
    // ring loop below (was two currentThread captures per step).
    Thread self = Thread.currentThread();
    // D-014: refuse an unsupported recursive carrier run before
    // pollIngress, drains, or dequeues. Queues and bindings stay
    // untouched; this is not Haskell recursion.
    if (carrierDispatchesOnAnyCap(self)) {
      if (recordTrace) {
        synchronized (RtsLock.LOCK) {
          trace.add("recursive-carrier-refuse step");
        }
      }
      return false;
    }
    // Wave 10: apply already-posted owner wakes on caps owned by this
    // thread BEFORE the global ingress poll, so queued wakes become
    // runnable without a spurious NioWait selectNow() syscall. Only
    // self-owned caps are drained here (the drain discipline requires
    // the owning carrier); foreign-owned caps are drained by their owner
    // and unbound caps by the per-capability bind-and-drain below.
    // W29AN: indexed loop (zero Iterator allocation per step, same order).
    // w291-e03: the capability count is read once per step and shared by
    // both ring loops (was one size() per loop head plus per iteration).
    int nCaps = caps.size();
    for (int i = 0; i < nCaps; i++) {
      Capability c = caps.get(i);
      if (c.hasPendingWork() && c.carrier == self) {
        drainOwnerInbox(c);
      }
    }
    pollIngress();
    // w291-e03: wrap by conditional subtract instead of modulo division
    // per probe. Invariants: rr < nCaps (every advance below wraps to 0
    // at nCaps and rr starts 0) and i < nCaps, so rr + i < 2 * nCaps and
    // one subtract yields exactly (rr + i) % nCaps, in the same visit
    // order. On an idle ring step() probes every capability, so the
    // modulo form paid nCaps divisions per empty step.
    for (int i = 0; i < nCaps; i++) {
      int idx = rr + i;
      if (idx >= nCaps) {
        idx -= nCaps;
      }
      Capability c = caps.get(idx);
      unbindOtherCaps(c, self);
      bindCarrier(c.id);
      // D-015: one owner activity spans drain, dequeue, STM resume, runOne,
      // and status/ack/cleanup — no unowned dequeue gap.
      OwnerActivity act = beginOwnerActivity(c);
      Fiber f = null;
      try {
        // O2-10: owner-only drain — this capability only.
        drainOwnerInbox(c);
        f = takeNext(c);
        if (f != null) {
          // w291-e03: modulo-free advance, same value as (idx + 1) % nCaps
          // for idx < nCaps (idx + 1 <= nCaps; equality wraps to 0).
          rr = idx + 1 == nCaps ? 0 : idx + 1;
          // Wave B3: the D-128 invalidation, traced run line, STM resume
          // arm, and dispatch are shared with stepCapabilitySlow (the
          // round-robin advance above stays inline; field order between
          // the two stores is unobservable).
          stepCapabilityServe(c, f);
        }
        act.markNormal();
      } finally {
        act.close();
      }
      if (f == null) {
        unbindCarrier(c, self);
        continue;
      }
      return true;
    }
    return false;
  }

  public void runUntilIdle() {
    int guard = 0;
    while (step()) {
      if (++guard > 100000) {
        throw new IllegalStateException("scheduler did not go idle");
      }
    }
  }

  /**
   * Synchronous throwTo. Residual delivery mechanics: see
   * {@link OwnershipResiduals} (W1.6). Must not bypass {@link #ready}'s owner
   * check (O2T-2 / OT-1): when the target capability has no bound carrier, or
   * the caller is not that carrier, enqueue happens only via
   * {@link #postToOwner} → owner {@link #applyThrowToMessage} (inbox until the
   * owner binds and drains). Never sync-deliver then {@link #ready} on an
   * unbound cap — that strands READY off every run queue.
   *
   * <p>Self-throw (W1.6 §6): immediate RAISE under every mask (no classify).
   *
   * <p>Slice B park SPI (design §2 option a): foreign/unbound builds
   * {@link MessageThrowTo} / {@link AsyncReq}, parks on {@link ThrowToBlocker}
   * (link → {@code postToOwner}); owner sync-enqueues then parks when the
   * request remains pending. {@code sender.blockedOn} is the throwTo Blocker,
   * never the target Fiber.
   */
  private volatile boolean throwToEverUsed;

  /**
   * Test seam (mirrors {@code TraceSink.gateHookForTest}): when non-null,
   * fired on the throwTo caller thread with no lock held at the two
   * park-decision pause points — the masked-slot arm before its park
   * section, and the slow-owner arm before its enqueue section — so a
   * schedule check can interpose a target death drain deterministically
   * between the probe/enqueue decision and the sender park. Production
   * never sets it; checks must clear it afterwards.
   */
  volatile Runnable throwToParkPauseHookForTest;

  private void fireThrowToParkPauseHookForTest() {
    Runnable hook = throwToParkPauseHookForTest;
    if (hook != null) {
      hook.run();
    }
  }

  public String throwTo(Fiber sender, Fiber target, HsException ex) {
    // W13-0: any throwTo# (including self-throw, which never enqueues) ends
    // no-async-throw speculation at a global safepoint; idempotent.
    RtsSwitchPoints.invalidateNoAsyncThrow();
    // Wave 19 Track 4: throwTo invalidates single-fiber unbounded speculation
    // before any enqueue or delivery (the NoAsyncThrow cascade above already
    // flips it; this documents the ordering contract explicitly).
    RtsSwitchPoints.invalidateSingleFiberUnbounded();
    throwToEverUsed = true;
    if (sender == target) {
      return selfThrow(sender, ex);
    }
    // D-015: explicit null checks matching MessageThrowTo BEFORE any lock
    // or activity, so a null argument throws the exact same NPE without
    // leaking a registered OwnerActivity depth.
    if (target == null) {
      throw new NullPointerException("target");
    }
    if (sender == null) {
      throw new NullPointerException("sender");
    }
    if (ex == null) {
      throw new NullPointerException("exception");
    }
    // D-015: owner selection under the lock — the target capId read, the
    // caps lookup, the carrier read, and the harness resolution all happen
    // in the SAME RtsLock section, and the owner-synchronous application
    // below registers its activity atomically with that decision. Neither
    // owner nor harness is cached first. Wave B3: the live-target half of
    // that section is {@link #throwToLiveProbeLocked} (re-entrant on this
    // same acquisition, so the atomicity is unchanged); only its slow-tail
    // record crosses into the post-lock dispatch below.
    boolean deadTarget = false;
    String fastResult = null;
    ThrowToBlocker fastBlocker = null;
    ThrowToSlowSel slow = null;
    synchronized (RtsLock.LOCK) {
      if (targetDone(target)) {
        // Wave 29W: fast dead path. The sender has nothing parked
        // (blockedOn == null, read under the lock) so the release below
        // is a trace-only no-op in fast mode; skip it entirely.
        // See Note [Scheduler Fast-Runtime Single Probe].
        if ((fastRuntimeAtInit || isFastRuntime())
            && !recordTrace
            && sender.scheduler == this
            && sender.blockedOn == null) {
          // Post-G/H phase attribution: throwTo at an already-dead target.
          RtsCounters.bumpThrowToDead();
          return "dead";
        }
        deadTarget = true;
      } else {
        Object probe = throwToLiveProbeLocked(sender, target, ex);
        if (probe instanceof String direct) {
          fastResult = direct;
        } else if (probe instanceof ThrowToBlocker fb) {
          fastBlocker = fb;
        } else {
          slow = (ThrowToSlowSel) probe;
        }
      }
    }
    if (deadTarget) {
      releaseThrowToSender(sender, target, "dead");
      RtsCounters.bumpThrowToDead();
      return "dead";
    }
    if (fastResult != null) {
      RtsCounters.bumpThrowToDirect();
      return fastResult;
    }
    if (fastBlocker != null) {
      // Slice G masked slot: the request is already queued inline on the
      // target (mask-hidden, so no synchronous delivery is possible — the
      // slow path would park here too); publish the sender park exactly
      // like the slow owner path's blocked arm. The delivered check and
      // the park share one RtsLock section (See Note [ThrowTo Sender
      // Park-vs-Delivery Atomicity] in throwToOwnerSlow): the target may
      // unmask and a carrier may deliver between the probe above and
      // this arm, and that release must not race ahead of the park and
      // strand the sender. Already delivered: never park, report the
      // synchronous delivery instead.
      boolean parked;
      boolean deadReleased = false;
      fireThrowToParkPauseHookForTest();
      synchronized (RtsLock.LOCK) {
        AsyncReq request = fastBlocker.request();
        // Death-released completion: the carrier may have finished and
        // ackThrowers claimed RELEASED (its sender release a no-op — no
        // park existed yet) between the probe above and this section.
        // A RAISED request still reports delivered; a RELEASED or DONE
        // target completes as "dead" and must never park after the
        // final acknowledgement.
        deadReleased =
            !request.delivered() && (request.released() || targetDone(target));
        parked = !deadReleased && !request.delivered();
        if (parked) {
          ThrowToBlocker.arrangePark(sender, fastBlocker);
        }
      }
      RtsCounters.bumpThrowToMaskedSlot();
      if (deadReleased) {
        releaseThrowToSender(sender, target, "dead");
        RtsCounters.bumpThrowToDead();
        return "dead";
      }
      if (!parked) {
        releaseThrowToSender(sender, target, "delivered");
        return "delivered";
      }
      return "blocked";
    }
    if (!slow.onOwner) {
      return throwToForeignSlow(sender, target, slow.msg, slow.harness, slow.targetGeneration, ex);
    }
    return throwToOwnerSlow(sender, target, ex, slow.msg, slow.harness, slow.act);
  }

  /**
   * Wave B3 (C2 {@code FreqInlineSize} audit): slow-path selection record
   * for {@link #throwTo}. Allocated only when the dead, direct, and masked
   * fast arms all decline — never on a hot path — so the hot entry keeps
   * zero wrapper allocation while the single lock section below still
   * commits the whole selection at once.
   */
  private static final class ThrowToSlowSel {
    final boolean onOwner;
    final AsyncHarness harness;
    final MessageThrowTo msg;
    final OwnerActivity act;
    /** Target generation at probe time (see AsyncReq); stamped on the request. */
    final ThreadId targetGeneration;

    ThrowToSlowSel(boolean onOwner, AsyncHarness harness, MessageThrowTo msg, OwnerActivity act,
        ThreadId targetGeneration) {
      this.onOwner = onOwner;
      this.harness = harness;
      this.msg = msg;
      this.act = act;
      this.targetGeneration = targetGeneration;
    }
  }

  /**
   * Wave B3 (C2 {@code FreqInlineSize} audit): live-target selection half
   * of {@link #throwTo}'s initial lock section, out of line so the hot
   * entry stays within its inline budget. Called with {@link
   * RtsLock#LOCK} held by the caller and performing no lock operation of
   * its own, so the target capId read, caps lookup, carrier read,
   * harness resolution, fast delivery attempts, and slow message/activity
   * registration still commit atomically (D-015) under that single
   * acquisition with exactly one selection — nothing runs twice. Returns
   * the direct fast {@code String}, the masked {@code
   * ThrowToBlocker}, or a {@code ThrowToSlowSel} for the post-lock slow
   * dispatch (the only path that allocates).
   */
  private Object throwToLiveProbeLocked(Fiber sender, Fiber target, HsException ex) {
    Capability c = caps.get(target.capId);
    Thread owner = c.carrier;
    // OT-1: unbound (owner == null) is not "on owner" — route via inbox.
    boolean onOwner = owner != null && owner == Thread.currentThread();
    AsyncHarness h = target.asyncHarness != null ? target.asyncHarness : c.async;
    // Wave 29W: fused single-lock owner-immediate delivery. Returns
    // "delivered" with zero MessageThrowTo / AsyncReq / ArrayDeque
    // allocation and zero OwnerActivity open/close, or null to run the
    // exact slow path below.
    String direct = tryThrowToDirectLocked(c, h, onOwner, sender, target, ex);
    if (direct != null) {
      return direct;
    }
    // Slice G: masked-target single-slot fast path (see
    // tryMaskedFastThrowToLocked). Installs the prepared request in
    // the target's inline slot and parks the sender on an owner-side
    // ThrowToBlocker with no post, no throwToRequests map entry, no
    // pending-deque allocation, and no OwnerActivity open/close.
    // Anything else runs the exact slow path below.
    ThrowToBlocker fb = tryMaskedFastThrowToLocked(c, h, onOwner, sender, target, ex);
    if (fb != null) {
      return fb;
    }
    // D-015: build/validate the immutable message BEFORE registering
    // any activity. MessageThrowTo rejects a null sender/exception,
    // and that ordinary NPE must not leak a registered depth (nulls
    // are already excluded above; this keeps the single check site).
    MessageThrowTo msg = new MessageThrowTo(target, sender, ex, true);
    OwnerActivity act = onOwner ? OwnerActivity.begin(this, c) : null;
    // Captured under the caller's RtsLock section, atomically with the
    // live-target probe above (see AsyncReq.targetGeneration).
    return new ThrowToSlowSel(onOwner, h, msg, act, target.threadId);
  }

  /**
   * Wave B3 (C2 {@code FreqInlineSize} audit): cold foreign/unbound arm of
   * {@link #throwTo}, out of line so the hot entry keeps zero {@code
   * invokedynamic} string concatenation and stays within its inline budget.
   * Verbatim: req prepare, blocker link, park, counter, and the gated trace.
   */
  private String throwToForeignSlow(
      Fiber sender, Fiber target, MessageThrowTo msg, AsyncHarness h, ThreadId targetGeneration,
      HsException ex) {
    // Foreign/unbound: prepare req + park; ThrowToBlocker.link posts (OU-6).
    // Never mutate shared AsyncHarness / target.pending (R-3).
    AsyncReq req = h.prepare(ex, throwToSource(sender), sender);
    req.targetGeneration = targetGeneration;
    ThrowToBlocker blocker = new ThrowToBlocker(this, msg, req, true);
    throwToRequests.put(msg, req);
    ThrowToBlocker.arrangePark(sender, blocker);
    RtsCounters.bumpThrowToSlowBlocked();
    if (recordTrace) {
      synchronized (RtsLock.LOCK) {
        trace.add("throwto-block " + sender.id + " target=" + target.id);
      }
    }
    return "blocked";
  }

  /**
   * Wave B3 (C2 {@code FreqInlineSize} audit): cold slow-owner arm of {@link
   * #throwTo}, out of line so the hot entry keeps zero {@code invokedynamic}
   * string concatenation and stays within its inline budget. Verbatim: the
   * owner delivery attempt, the {@code OwnerActivity} try/finally, and the
   * phase attribution.
   */
  private String throwToOwnerSlow(
      Fiber sender,
      Fiber target,
      HsException ex,
      MessageThrowTo msg,
      AsyncHarness h,
      OwnerActivity act) {
    String result;
    boolean throwNormal = false;
    try {
      // Direct-owner path: enqueue, marker check, and delivery decision
      // in ONE RtsLock section (marker claims take the same lock), so a
      // bound carrier claiming the target in between can never have its
      // running stack unwound from here. The undelivered sender park
      // is arranged inside this same section (see Note below); the
      // carrier's own safe-point poll then delivers and releases it.
      boolean deliveredNow = false;
      boolean deadNow = false;
      fireThrowToParkPauseHookForTest();
      synchronized (RtsLock.LOCK) {
        // Fresh dead-target check inside this section: the carrier may
        // have finished (DONE + ackThrowers) between the probe section
        // and this one. Enqueueing or parking now would strand the
        // sender after the final acknowledgement; complete as "dead".
        if (targetDone(target)) {
          deadNow = true;
        } else {
          AsyncReq mine = h.throwTo(target, ex, throwToSource(sender), sender);
          mine.targetGeneration = target.threadId;
          // Bound dispatching target: pending stays on the fiber and the
          // carrier delivers it at its safe point or BLOCK transition,
          // releasing the sender there (TD-1) -- never unwind its stack
          // from this owner thread while the carrier runs it unlocked.
          boolean dispatchingBound = target.osBound && isDispatchingFiber(target);
          if (!dispatchingBound && AsyncHarness.deliverable(target)) {
            boolean wasBlocked = target.blockedOn != null;
            int st = h.tryDeliver(target, "throwto");
            if (st == Abi.RAISE) {
              // Deferred LOST leaves the fiber linked (BLOCKED + waitToken) while a
              // hand-off/wake is in flight — do not call ready(); the owner drain
              // enqueues. Throw only when ready refuses a truly stranded state
              // (unbound / foreign / DONE), not the linked pending-wake case (OU-2).
              boolean linkedPendingWake =
                  target.state == FiberState.BLOCKED || target.waitToken != null;
              if ((wasBlocked || target.blockedOn == null) && !linkedPendingWake) {
                if (!ready(target)) {
                  throw new IllegalStateException(
                      "ready refused after throwTo deliver fiber=" + target.id);
                }
              }
              // Raise-site release is inside tryDeliver / applyCancelResult (TD-1).
              deliveredNow = mine.delivered();
            }
          }
          // Wave 19 Track 4: tryDeliver may have committed a raise on a RUNNING
          // target on another capability; refresh its poll word promptly.
          target.refreshPollFlags();
          // Note [ThrowTo Sender Park-vs-Delivery Atomicity]
          // ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
          // The undelivered sender park is arranged INSIDE this same
          // RtsLock section, not after it. Carrier delivery (pollAsync /
          // tryDeliver) also takes RtsLock, so no delivery can commit and
          // release the sender between the deliveredNow decision above and
          // the park: a release that raced ahead of arrangePark would find
          // sender.blockedOn still null, degrade to a trace-only no-op in
          // releaseThrowToSender, and strand the sender BLOCKED on a
          // blocker whose request already delivered. Parking inside the
          // section orders park-before-release on every interleaving;
          // arrangePark only mutates wait-index/blockedOn state under the
          // same (reentrant) lock and never waits or posts here
          // (postOnLink=false), so the frozen lock order is unchanged.
          // Death-released completion (same rule as the masked arm): a
          // RELEASED or DONE target at the park decision completes as
          // "dead" — the final ack already ran, so parking would strand.
          if (!deliveredNow && (mine.released() || targetDone(target))) {
            deadNow = true;
          } else if (!deliveredNow) {
            ThrowToBlocker blocker = new ThrowToBlocker(this, msg, mine, false);
            ThrowToBlocker.arrangePark(sender, blocker);
          }
        }
      }
      if (deadNow) {
        result = "dead";
      } else if (deliveredNow) {
        result = "delivered";
      } else {
        // Still pending and already parked above, inside the lock section
        // (owner already enqueued; no post).
        if (recordTrace) {
          synchronized (RtsLock.LOCK) {
            trace.add("throwto-block " + sender.id + " target=" + target.id);
          }
        }
        result = "blocked";
      }
      throwNormal = true;
    } finally {
      if (throwNormal) {
        act.markNormal();
      }
      act.close();
    }
    // Post-G/H phase attribution: the slow owner path settled here (the
    // fast direct/masked/dead arms returned above with their own counts).
    // The outer ENABLED gate folds the whole attribution away when
    // counters are off, so the hot path keeps zero extra branches.
    if (RtsCounters.ENABLED) {
      if ("blocked".equals(result)) {
        RtsCounters.bumpThrowToSlowBlocked();
      } else if ("delivered".equals(result)) {
        RtsCounters.bumpThrowToSlowDelivered();
      } else if ("dead".equals(result)) {
        RtsCounters.bumpThrowToDead();
      }
    }
    return result;
  }

  /**
   * Wave 29W fused single-lock owner-immediate {@code throwTo} delivery.
   * Caller holds {@link RtsLock#LOCK} (called from inside {@link
   * #throwTo}'s initial section, same lock order as {@link
   * AsyncHarness#tryDeliver}). Returns {@code "delivered"} when the raise
   * committed synchronously with zero allocation (no {@link MessageThrowTo},
   * no {@link AsyncReq}, no {@link java.util.ArrayDeque}, no {@link
   * OwnerActivity} open/close, one {@code refreshPollFlags}), or {@code
   * null} to run the exact slow path (any other {@code blockedOn} kind,
   * LOST/NOT_INTERRUPTIBLE, masked, tracing, cross-capability, migration,
   * custom harness, foreign/unparked sender, or an already-committed raise
   * all fall through untouched).
   *
   * <p>Entry filters mirror the slow path's delivery preconditions: the
   * target is live (checked by the caller), unmasked for its current wait
   * ({@link AsyncHarness#maskAllows}), and has no queued or deferred
   * request that an immediate raise could reorder (D-014/OU-2). Only the
   * two hot park shapes ({@link MVar} and {@link TimerService.Handle},
   * both {@code INTERRUPTIBLE} {@link Blocker}s) take the {@code
   * clearBlockForAsync} fast path; a {@link Thunk} black-hole wait (never
   * interruptible), {@code TVar}, {@code NioWait}, or {@link
   * ThrowToBlocker} park falls through to the slow path. {@code
   * AsyncHarness.isFastRuntime() && h == c.async} is required because in
   * default mode (or with a custom test harness) unit tests inspect
   * {@code lastRaised()}, which only the slow path records.
   */
  private String tryThrowToDirectLocked(
      Capability c, AsyncHarness h, boolean onOwner, Fiber sender, Fiber target, HsException ex) {
    // WO-W40-CATCH-P4: same-capability cooperative short-circuit. The gate
    // admits any sender/target pair on ONE capability (structural
    // {@code singleCap} or a shared {@code capId} on a multi-cap scheduler:
    // {@code c} is already the target's capability and {@code onOwner} is its
    // owner), with the cheapest structural probes first and the
    // property/mask probes last. Cross-capability and complex cases decline
    // to the exact slow path bit-for-bit. The single {@link RtsLock#LOCK}
    // section is retained deliberately: run-queue appends and {@code capId}
    // commits are only thread-confined under the lock (migration, foreign
    // wakes), so a lock-free commit would race them.
    if (!onOwner
        || recordTrace
        || sender.capId != target.capId
        || pendingMigrationCount != 0
        || h != c.async
        || sender.scheduler != this
        || sender.blockedOn != null
        || target.deliveringAsync
        // Bound dispatching target: the carrier owns the stack; commit
        // no raise here (unlocked delivery). Decline to the slow path,
        // which enqueues pending only; the carrier delivers at its
        // safe point or BLOCK transition (see Note [Bound carrier handoff]).
        || (target.osBound && c.dispatchingFiber == target)
        || target.raised != null
        || target.deferredAsync != null
        || target.hasPendingAsync()
        // See Note [Scheduler Fast-Runtime Single Probe].
        || !(fastRuntimeAtInit || isFastRuntime())
        || !AsyncHarness.isFastRuntime()
        || !AsyncHarness.maskAllows(target)) {
      return null;
    }
    Object block = target.blockedOn;
    if (block == null) {
      return throwToDirectUnblockedLocked(c, sender, target, ex);
    }
    if (block instanceof MVar || block instanceof TimerService.Handle) {
      return throwToDirectBlockedLocked(c, target, ex);
    }
    return null;
  }

  /**
   * Wave 29AX Case A of {@link #tryThrowToDirectLocked}: unmasked
   * running/ready target — commit the raise directly. Caller holds {@link
   * RtsLock#LOCK} and all entry filters above hold.
   */
  private String throwToDirectUnblockedLocked(Capability c, Fiber sender, Fiber target, HsException ex) {
    // The slow path funnels through clearBlockForAsync's Stm.cancel leg
    // here: with blockedOn == null that only clears watches and an armed
    // STM resume (never parks), so replicate it for exact parity — an
    // STM-retry fiber woken but not yet resumed carries stmResumeBody
    // with blockedOn == null, and the slow path drops that resume.
    Stm.cancel(target);
    target.deliveringAsync = true;
    target.raised = ex;
    // Slice 4: async delivery stamps the target's CCS (upstream
    // raiseAsync snapshots the target TSO), same gate as Fiber.raise.
    CostCentreStack.stampRaiseSite(target, ex);
    // Deferred LOST leaves the fiber linked (BLOCKED + waitToken) while a
    // hand-off/wake is in flight — do not call ready(); the owner drain
    // enqueues (OU-2). Mirrors the slow path's (wasBlocked ||
    // blockedOn == null) && !linkedPendingWake shape (wasBlocked is false
    // here, blockedOn is still null after the Stm.cancel above).
    // Zero-alloc dispatch check: the gate proved sender and target share
    // this capability, so read its marker directly — isDispatchingFiber's
    // enhanced-for allocates an ArrayList iterator per call.
    boolean linkedPendingWake =
        target.state == FiberState.BLOCKED || target.waitToken != null;
    // See Note [Fused Yield Requeue]: the throwTo entry section holds RtsLock.LOCK.
    if (!linkedPendingWake && c.dispatchingFiber != target && !readyLocked(target)) {
      throw new IllegalStateException("ready refused after throwTo deliver fiber=" + target.id);
    }
    target.refreshPollFlags();
    return "delivered";
  }

  /**
   * Wave 29AX Case B of {@link #tryThrowToDirectLocked}: interruptibly
   * parked target — the exact slow-path cancel under the same lock order.
   * Caller holds {@link RtsLock#LOCK} and all entry filters above hold.
   * REMOVED commits the raise directly; LOST/NOT_INTERRUPTIBLE returns
   * {@code null} to run the slow path untouched (its cancel is
   * side-effect free, so re-running it there is exact).
   */
  private String throwToDirectBlockedLocked(Capability c, Fiber target, HsException ex) {
    CancelResult cr = target.clearBlockForAsync();
    if (cr == CancelResult.REMOVED) {
      target.deliveringAsync = true;
      target.raised = ex;
      // Slice 4: async delivery stamps the target's CCS, same gate as Fiber.raise.
      CostCentreStack.stampRaiseSite(target, ex);
      target.deferredLostToken = null;
      boolean linkedPendingWake =
          target.state == FiberState.BLOCKED || target.waitToken != null;
      // Zero-alloc dispatch check: see Case A (same capability per the gate).
      // See Note [Fused Yield Requeue]: the throwTo entry section holds RtsLock.LOCK.
      if (!linkedPendingWake && c.dispatchingFiber != target && !readyLocked(target)) {
        throw new IllegalStateException("ready refused after throwTo deliver fiber=" + target.id);
      }
      target.refreshPollFlags();
      return "delivered";
    }
    return null;
  }

  /**
   * Slice G masked-target single-slot fast path (see Note [Slice G masked
   * throwTo slot] in {@link Fiber}). Caller holds {@link RtsLock#LOCK}
   * (called from inside {@link #throwTo}'s initial section, same lock order
   * as {@link AsyncHarness#tryDeliver}). When a {@code throwTo} arrives on
   * a same-capability mask-hidden target with zero queued or deferred
   * requests, installs the prepared {@link AsyncReq} in the target's inline
   * slot and returns an owner-side {@link ThrowToBlocker} (no post, no
   * {@code throwToRequests} map entry) for the sender park; the caller parks
   * the sender exactly like the slow owner path's blocked arm and returns
   * {@code "blocked"}. Returns {@code null} to run the exact slow path.
   *
   * <p>Entry filters mirror the slow path's blocked outcome bit-for-bit:
   * {@link AsyncHarness#maskAllows} is false, so neither the owner path nor
   * the inbox path could deliver synchronously — both would enqueue and
   * park. The second sender finds {@link Fiber#hasPendingAsync} true and
   * escalates to the exact slow path, whose newer deque entries drain
   * before the older slot, preserving native LIFO order. Mask-bypassing
   * kills, cross-capability and unbound targets, custom harnesses, foreign
   * senders, tracing, migrations, and any live raise/defer state all
   * decline untouched. General-purpose: no mask literals, no benchmark or
   * symbol special-casing (INV-QUAL-006).
   */
  private ThrowToBlocker tryMaskedFastThrowToLocked(
      Capability c, AsyncHarness h, boolean onOwner, Fiber sender, Fiber target, HsException ex) {
    // Cheap structural gates first: no target mutation on decline.
    if (!onOwner
        || recordTrace
        || sender.capId != target.capId
        || pendingMigrationCount != 0
        || h != c.async
        || sender.scheduler != this
        || target.scheduler != this
        || sender.blockedOn != null
        || target.deliveringAsync
        || target.raised != null
        || target.deferredAsync != null
        // See Note [Scheduler Fast-Runtime Single Probe].
        || !(fastRuntimeAtInit || isFastRuntime())
        || !AsyncHarness.isFastRuntime()
        || AsyncHarness.maskAllows(target)) {
      return null;
    }
    // Queue gate: a settled slot occupant is garbage — drop it and proceed.
    // Any live occupant (slot or deque) escalates to the exact slow path
    // so a second sender's newer request drains first (native LIFO).
    target.dropSettledMaskedSlot();
    if (target.hasPendingAsync()) {
      return null;
    }
    AsyncReq req = h.prepare(ex, throwToSource(sender), sender);
    req.targetGeneration = target.threadId;
    target.maskedSlot = req;
    // The queued leg of the poll word changes here (mirrors enqueueAsync;
    // NoAsyncThrow was already invalidated at throwTo entry).
    target.refreshPollFlags();
    MessageThrowTo msg = new MessageThrowTo(target, sender, ex, true);
    // Owner already holds the target: no post (matches the slow owner
    // path's postOnLink=false), no map entry, no OwnerActivity.
    return new ThrowToBlocker(this, msg, req, false);
  }

  /**
   * Self-throw: raise immediately under every mask (no classify). Sets
   * {@link Fiber#deliveringAsync} so the DO-2 raise gate enters the RAISE arm.
   */
  private String selfThrow(Fiber self, HsException ex) {
    if (targetDone(self)) {
      if (recordTrace) {
        synchronized (RtsLock.LOCK) {
          trace.add("throwto-ack " + self.id + " dead");
        }
      }
      return "dead";
    }
    AsyncReq req = new AsyncReq(0L, ex, "self", self);
    if (!req.claimRaised()) {
      throw new IllegalStateException("self-throw claim failed");
    }
    if (self.raised != null && self.raised != ex) {
      if (recordTrace) {
        synchronized (RtsLock.LOCK) {
          trace.add("throwto-self-refuse-overwrite " + self.id);
        }
      }
      return "blocked";
    }
    self.deliveringAsync = true;
    self.raised = ex;
    // Slice 4: self-throw delivery stamps the target (= self), same gate as Fiber.raise.
    CostCentreStack.stampRaiseSite(self, ex);
    if (self.asyncHarness != null) {
      self.asyncHarness.record("self-throw " + req + " mask=" + self.mask);
    }
    if (recordTrace) {
      synchronized (RtsLock.LOCK) {
        trace.add("throwto-ack " + self.id + " delivered");
      }
    }
    return "delivered";
  }

  /**
   * Release senders blocked on {@code target} once it has died. Clears pending
   * and deferred; claims RELEASED on unraised requests; no raise on DONE.
   * Wakes every sender parked on a {@link ThrowToBlocker} for {@code target}.
   */
  public void ackThrowers(Fiber target, String ack) {
    // See Note [Scheduler Fast-Runtime Single Probe]: per-termination single
    // probe; the death-drain gate below is the hottest ackThrowers caller.
    boolean fastRuntime = fastRuntimeAtInit || isFastRuntime();
    if (fastRuntime
        && !throwToEverUsed
        && target.deferredAsync == null
        && !target.hasPendingAsync()
        && throwToRequests.isEmpty()
        // WO-W40-CATCH-P4: generic Fiber.park with a ThrowToBlocker links a
        // wait edge without passing through throwTo(), so throwToEverUsed
        // stays false while the index is live. waiterCount is volatile, so
        // this emptiness probe is lock-free; a live edge takes the locked
        // drain below instead of stranding the sender.
        && throwToWaitIndex.isEmpty()) {
      target.deferredLostToken = null;
      return;
    }
    // Death drain of deferred + inbox-pending requests (design §5): claim
    // RELEASED on unraised requests; wake each request's sender. Allocated
    // only when something is actually queued, so the common no-async exit
    // performs zero allocation here.
    if (target.deferredAsync != null || target.hasPendingAsync()) {
      java.util.ArrayList<AsyncReq> drained = new java.util.ArrayList<>();
      // Death drain of deferred + pending under RtsLock: serialized
      // against carrier poll/enqueue on the same pending state.
      synchronized (RtsLock.LOCK) {
        if (target.deferredAsync != null) {
          drained.add(target.deferredAsync);
          target.deferredAsync = null;
        }
        target.deferredLostToken = null;
        drained.addAll(target.drainPendingAsync());
      }
      for (AsyncReq req : drained) {
        if (req.state() == AsyncReq.State.PENDING) {
          req.claimReleased();
        }
        if (req.sender != null) {
          releaseThrowToSender(req.sender, target, ack);
        }
      }
    } else {
      target.deferredLostToken = null;
    }
    // O(1) waiter drain: every sender parked on target (ThrowToBlocker or
    // legacy direct pin) is indexed at park time under RtsLock.LOCK, so the
    // dying target needs one lock acquisition and no registry scan. Link in
    // arrangePark and DONE publication under the same lock are totally
    // ordered: a park before DONE is drained here; a DONE before park is
    // released by the throwTo/targetDone fast path or the owner message
    // apply. Skipping the lock here would be unsafe (a concurrent link
    // could be missed); the uncontended O(1) lock is what we keep.
    java.util.ArrayList<Fiber> blockedSenders = null;
    synchronized (RtsLock.LOCK) {
      java.util.List<Fiber> waiters = throwToWaitIndex.removeAll(target);
      if (waiters != null) {
        for (Fiber f : waiters) {
          // Death-drain pointer hygiene: the drained edges are already gone
          // from this index, so a sender with no remaining edge here must
          // not keep pointing at it — including DONE or re-parked senders
          // skipped below. A sender re-parked onto a newer wait in this
          // same index keeps its pointer (hasSender); a sender whose live
          // wait lives in another index is never touched.
          if (f.lastThrowToWaitIndex == throwToWaitIndex
              && !throwToWaitIndex.hasSender(f)) {
            f.lastThrowToWaitIndex = null;
          }
          // Parity with the legacy scan: never release the target itself,
          // never wake an already-DONE sender, and never wake a sender
          // whose live wait moved elsewhere (re-parked or cleared after
          // the edge was drained). removeAll already purged the drained
          // edges from the index.
          if (f == target || f.state == FiberState.DONE) {
            continue;
          }
          if (!(f.blockedOn == target
              || (f.blockedOn instanceof ThrowToBlocker tb && tb.target() == target))) {
            continue;
          }
          if (blockedSenders == null) {
            blockedSenders = new java.util.ArrayList<>(waiters.size());
          }
          blockedSenders.add(f);
        }
      }
      if (target.asyncHarness != null) {
        target.asyncHarness.noteDeath(target);
      }
      if (!fastRuntime && recordTrace) {
        trace.add("throwto-release " + target.id + " " + ack);
      }
    }
    if (blockedSenders != null) {
      for (Fiber f : blockedSenders) {
        releaseThrowToSender(f, target, ack);
      }
    }
  }

  private static boolean targetDone(Fiber f) {
    return f.state == FiberState.DONE || f.faultMessage() != null;
  }

  /**
   * Slice G: offer a DONE fiber's carrier shell to the capability-local
   * pool (see Note [Slice G fiber carrier recycling] in {@link Fiber}).
   * Fail-closed: {@link Fiber#isQuiescentForCarrierReuse} declines anything
   * that is not a fully drained, released, unblocked DONE shell, and the
   * pool declines when full — either way the fiber drops for GC exactly as
   * before. Fast-runtime only, so default-mode behavior is bit-for-bit
   * unchanged. May be called with or without {@link RtsLock#LOCK} (the pool
   * is a leaf lock that never blocks on the global lock, same discipline
   * as {@link StackBankPool}).
   */
  void maybeRecycleCarrier(Fiber f) {
    // See Note [Scheduler Fast-Runtime Single Probe].
    if (!(fastRuntimeAtInit || isFastRuntime())) {
      return;
    }
    // ThreadId lifetime retirement (See Note [ThreadId Lifetime Retirement]
    // in ThreadId): quiescence check, authentic-holder retirement, and pool
    // release are one coordinated RtsLock section, so a racing kill either
    // holds its scoped dispatch pin (holderPins != 0 declines pooling) or
    // resolves after retirement (authentic-retired no-op) — never in
    // between. Lock order is RtsLock -> carrier-pool leaf lock, the same
    // order as checkout.
    synchronized (RtsLock.LOCK) {
      if (!f.isQuiescentForCarrierReuse()) {
        return;
      }
      int c = f.capId;
      if (c < 0 || c >= caps.size()) {
        return;
      }
      ThreadId authentic = f.threadId;
      // isQuiescentForCarrierReuse proved authentic != null, fiber == f,
      // not retired. Freeze the terminal snapshot (status is FINISHED/DIED
      // by faultMessage, as in ThreadOps.status) and retire before the shell
      // becomes pool-available.
      int terminalStatus =
          f.faultMessage() != null ? ThreadOps.DIED : ThreadOps.FINISHED;
      authentic.retire(
          terminalStatus,
          f.capId,
          f.capabilityLocked,
          f.label,
          f.allocCounter.get(),
          f.allocatedStackBytes());
      caps.get(c).carrierPool.release(f);
    }
  }

  /**
   * Slice G test seam: total carrier-shell checkouts served from the
   * capability pools (sum over capabilities). Caller holds no lock.
   */
  long carrierReuseCountForTest() {
    long n = 0L;
    for (int i = 0, len = caps.size(); i < len; i++) {
      n += caps.get(i).carrierPool.acquireHits();
    }
    return n;
  }

  /**
   * Global semantic safepoint. Succeeds only when no fiber is marked in the
   * accelerator. A failure is a bounded incident, not a partial trace.
   */
  public boolean handshake() {
    synchronized (RtsLock.LOCK) {
      for (Capability c : caps) {
        for (Fiber f : c.runq) {
          if (f.inAccelerator) {
            if (recordTrace) {
              trace.add("safepoint-incident");
            }
            return false;
          }
        }
      }
      if (recordTrace) {
        trace.add("safepoint-ok");
      }
      return true;
    }
  }

  /**
   * Bounded bound-carrier quiescence for shutdown (bound-stop68): wait,
   * joins only, until no live non-self bound carrier remains registered
   * in {@link #boundTasks} or one total {@code budgetNanos} deadline
   * expires. A parked carrier wakes on the per-pass
   * {@link #signalBoundCarriersLocked()} and exits at its loop top
   * ({@code stopped} is already set by the caller); a dispatching
   * carrier exits after its current dispatch returns. Never interrupts
   * a carrier (an interrupt is not Haskell delivery, INV-RTS-001, and
   * {@code awaitCarrierSignal} consumes it as a spurious wake), never
   * joins the calling thread (the startup main carrier is registered
   * for the whole run), and never blocks under {@link RtsLock#LOCK} or
   * any task monitor: snapshots and signals happen in brief locked
   * sections (frozen RtsLock -&gt; monitor order) and every join happens
   * lock-free, so a carrier needing the lock at its loop top, finish,
   * or exit-unregister always progresses. Refuses immediately (false,
   * no join) when the calling thread is itself mid-dispatch, even
   * when no other carrier is live -- an owned
   * dispatcher never blocks: a bound fiber dispatching on this thread,
   * or any dispatch marker on a capability this thread carries. A
   * non-positive budget only snapshots. Re-snapshots after every pass
   * because a dispatching carrier can fork a new bound carrier
   * mid-quiescence. An interrupt of the joining thread restores the
   * interrupt flag and aborts as not-quiesced; no retry loop. Records
   * the outcome in {@link #shutdownBoundQuiesced} /
   * {@link #shutdownLiveBoundCarriers} for {@code Main}'s finalizer
   * gate. Package-private for {@code Main} and its checks.
   */
  boolean quiesceBoundCarriers(long budgetNanos) {
    Thread self = Thread.currentThread();
    long deadline = System.nanoTime() + Math.max(0L, budgetNanos);
    for (;;) {
      List<Thread> live;
      boolean selfDispatching;
      synchronized (RtsLock.LOCK) {
        selfDispatching = selfDispatchingLocked(self);
        live = liveBoundCarriersLocked(self);
        if (!live.isEmpty() && !selfDispatching) {
          signalBoundCarriersLocked();
        }
      }
      if (selfDispatching) {
        // Checked before the empty-live fast path: mid-dispatch refusal
        // is immediate even when no other carrier is live (the caller
        // itself is excluded from {@code live}), so a reentrant
        // shutdown from dispatch never proceeds to sweep its own fiber.
        recordBoundQuiescence(false, live);
        return false;
      }
      if (live.isEmpty()) {
        recordBoundQuiescence(true, live);
        return true;
      }
      if (deadline - System.nanoTime() <= 0L) {
        recordBoundQuiescence(false, live);
        return false;
      }
      for (Thread carrier : live) {
        long remaining = deadline - System.nanoTime();
        if (remaining <= 0L || !carrier.isAlive()) {
          continue;
        }
        try {
          carrier.join(remaining / 1_000_000L, (int) (remaining % 1_000_000L));
        } catch (InterruptedException interrupted) {
          Thread.currentThread().interrupt();
          recordBoundQuiescence(false, live);
          return false;
        }
      }
    }
  }

  /** Caller holds {@link RtsLock#LOCK}. True when this thread is mid-dispatch. */
  private boolean selfDispatchingLocked(Thread self) {
    for (Capability cap : caps) {
      Fiber dispatching = cap.dispatchingFiber;
      if (dispatching == null) {
        continue;
      }
      if (cap.carrier == self) {
        return true;
      }
      BoundTask task = boundTasks.get(dispatching);
      if (task != null && task.boundCarrier() == self) {
        return true;
      }
    }
    return false;
  }

  /**
   * Distinct live bound carriers other than {@code self}. Caller holds
   * {@link RtsLock#LOCK}. Dead-but-registered and created-but-unstarted
   * ({@code !isAlive()}) associations are already quiesced.
   */
  private List<Thread> liveBoundCarriersLocked(Thread self) {
    List<Thread> live = new ArrayList<>();
    for (BoundTask task : boundTasks.values()) {
      Thread carrier = task.boundCarrier();
      if (carrier == null || carrier == self || !carrier.isAlive()) {
        continue;
      }
      boolean seen = false;
      for (Thread known : live) {
        if (known == carrier) {
          seen = true;
          break;
        }
      }
      if (!seen) {
        live.add(carrier);
      }
    }
    return live;
  }

  /** Publish the quiescence outcome; names first so readers see a coherent pair. */
  private void recordBoundQuiescence(boolean quiesced, List<Thread> live) {
    List<String> names = new ArrayList<>(live.size());
    for (Thread carrier : live) {
      names.add(carrier.getName());
    }
    shutdownLiveBoundCarriers = List.copyOf(names);
    shutdownBoundQuiesced = quiesced;
  }

  /** True exactly when the last {@link #quiesceBoundCarriers(long)} found no live non-self bound carrier. */
  boolean shutdownBoundQuiesced() {
    return shutdownBoundQuiesced;
  }

  /**
   * Names of the live non-self bound carriers at the last refused
   * quiescence; empty after a self-dispatch refusal (the caller is
   * excluded) and after a successful quiescence.
   */
  List<String> shutdownLiveBoundCarriers() {
    return shutdownLiveBoundCarriers;
  }

  /**
   * Stop the scheduler. Applies every undrained inbox message (WE-3), then
   * settles every registered non-DONE fiber (O2-6). Does not drop undrained
   * messages after the final drain.
   *
   * <p>Bound-stop68 order: {@code stopped} + an early carrier signal,
   * the lane detaches (they may wake a carrier in a native wait), then
   * bounded bound-carrier quiescence -- no census or global finalizer
   * runs while a live bound carrier may still dispatch Haskell state.
   * Only a quiesced shutdown takes {@link #drainFinalizersAtShutdown()}
   * at all (staged spawn, forced census leg, bounded drain); on
   * refusal staged deaths and the owed pass are left untouched, so
   * no finalizer re-enters while a carrier may still dispatch. A
   * wedged carrier is left to retire at its next safe point (loop-top
   * {@code stopped||DONE}) and is recorded for {@code Main}'s gate,
   * never force-stopped. A second quiescence after the finalizer
   * drain catches a bound fork spawned by a finalizer fiber.
   */
  public void shutdown() {
    // Wave 19 Track 4: shutdown (like SIGINT delivery) must break unbounded
    // loops promptly: invalidate before settling any fiber.
    RtsSwitchPoints.invalidateSingleFiberUnbounded();
    stopped = true;
    synchronized (RtsLock.LOCK) {
      signalBoundCarriersLocked();
    }
    FdWaitOps.detach(this);
    SafeIoOps.detach(this);
    OpenRequestOps.detach(this);
    OfdWaitOps.detach(this);
    ProcessWaitOps.detach(this);
    SemaphoreWaitOps.detach(this);
    signalIngress.close();
    SignalWaitOps.detach(this);
    // D-126: the strerror lane keeps no waiter past shutdown either.
    StrerrorOps.detachScheduler(this);
    if (timers != null) {
      timers.shutdown();
    }
    if (nio != null) {
      try {
        nio.close();
      } catch (java.io.IOException ignored) {
        // best-effort
      }
    }
    // bound-stop68: live bound carriers quiesce before any census or
    // finalizer leg (w275-s3b settlement below keeps its semantics on
    // the quiesced path and is skipped entirely -- staged deaths and
    // the owed pass untouched -- when a carrier is wedged in native
    // code or the caller is itself mid-dispatch).
    boolean boundQuiesced = quiesceBoundCarriers(BOUND_CARRIER_QUIESCE_BUDGET_NANOS);
    if (boundQuiesced) {
      drainFinalizersAtShutdown();
      boundQuiesced = quiesceBoundCarriers(BOUND_CARRIER_QUIESCE_BUDGET_NANOS);
    }
    if (!boundQuiesced) {
      // boundlock70: a live bound carrier refused quiescence and may
      // still be inside dispatch/native code mutating its bound fiber.
      // The sweep below would mark that fiber DONE and clear its
      // waits/queues concurrently, then the carrier would resume
      // Haskell execution after shutdown returns. Skip the teardown
      // sweep entirely: fibers, queues, and waits stay coherent for
      // the carrier to observe stopped at its loop top and retire on
      // its own thread (recorded for Main's gate, never force-stopped).
      // A refusal here implies live non-self carriers, or a
      // reentrant mid-dispatch caller (quiescence refuses
      // self-dispatch even when no other carrier is live).
      synchronized (RtsLock.LOCK) {
        // Note [Safe adjustor child settlement]: no settle of this
        // scheduler outlives shutdown even on the wedged path.
        detachAdjustorLocked();
        signalBoundCarriersLocked();
      }
      return;
    }
    for (Capability c : caps) {
      drainOwnerInbox(c);
    }
    synchronized (RtsLock.LOCK) {
      for (Fiber f : registry) {
        if (f.state != FiberState.DONE) {
          // Unlink BEFORE clearing: a cross-scheduler throwTo wait is
          // indexed in the TARGET fiber's scheduler, so dropping the edge
          // through the blocker's owner keeps no (target, deadSender)
          // retention behind in any foreign ThrowToWaitIndex.
          Object blocker = f.blockedOn;
          if (blocker instanceof ThrowToBlocker || blocker instanceof Fiber) {
            unlinkThrowToWaiter(blocker, f);
          }
          // Replacement re-park (Wave 8-1 P2): the sender may also be
          // registered in a previous foreign index that blockedOn no longer
          // names — prune it as well so shutdown settles every wait at once.
          if (f.lastThrowToWaitIndex != null) {
            f.lastThrowToWaitIndex.removeSender(f);
            f.lastThrowToWaitIndex = null;
          }
          f.blockedOn = null;
          f.waitToken = null;
          f.state = FiberState.DONE;
          // W21-3: shutdown terminates many fibers at once; one epoch bump
          // below covers the batch (see after the loop).
        } else if (f.lastThrowToWaitIndex != null) {
          // DONE fibers skip wait settlement above, but a waiter that
          // faulted while parked (skipped by the death drain's DONE filter)
          // may still point at an index — prune it as well so no sender
          // reference outlives its wait.
          f.lastThrowToWaitIndex.removeSender(f);
          f.lastThrowToWaitIndex = null;
        }
      }
      // W21-3: batch termination invalidates the cached census once.
      bumpThreadCensusLocked();
      // Note [Safe adjustor child settlement]: the sweep above marks
      // fibers DONE directly, bypassing capture — detach every live
      // settle of this scheduler in this same lock section (roots
      // released, lane unlinked, nothing posted or forked after stop).
      detachAdjustorLocked();
      // All waits settle at once; no edge may outlive the waits it mirrors.
      throwToWaitIndex.clear();
      for (Capability c : caps) {
        for (Fiber f : c.runq) {
          f.runQueueCap = -1;
        }
        c.runq.clear();
        // Messages posted after the final drain are applied or left; do not
        // clear (freeze: dropping the inbox is not defined).
      }
      // See Note [B3 Handoff Visibility]: every registry fiber is DONE
      // above, so no stashed fiber can outlive the queues.
      directHandoff = null;
      // w275-s3b: no finalizer fiber outlives the sweep either.
      weakFamily.clear();
      // Bound cleanup: wake every suspended bound carrier; its loop
      // re-checks under this lock, observes stopped/DONE, and returns
      // into its forkOS_exit bracket (detach + unregister) on its own
      // carrier thread. No carrier is interrupted or joined here.
      signalBoundCarriersLocked();
      if (recordTrace) {
        trace.add("shutdown");
      }
    }
  }

  /**
   * Package helper: inbox splice under migrate (O2-7). Lives here as a nested
   * type so Capability stays free of migrate policy.
   */
  private static final class ArrayDequeDrain {
    private ArrayDequeDrain() {}

    static void moveFiberMessages(
        java.util.ArrayDeque<Message> from, java.util.ArrayDeque<Message> to, Fiber f) {
      if (from.isEmpty()) {
        return;
      }
      java.util.ArrayDeque<Message> kept = new java.util.ArrayDeque<>();
      java.util.ArrayDeque<Message> moved = new java.util.ArrayDeque<>();
      Message m;
      while ((m = from.pollFirst()) != null) {
        if (m.target() == f) {
          moved.addLast(m);
        } else {
          kept.addLast(m);
        }
      }
      from.addAll(kept);
      // Prepend moved messages so they stay ahead of newer posts at dest.
      while (!moved.isEmpty()) {
        to.addFirst(moved.pollLast());
      }
    }
  }
}
