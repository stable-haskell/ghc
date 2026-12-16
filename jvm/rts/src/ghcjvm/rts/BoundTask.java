// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Bound-task attachment, epoch/phase transfer, RELEASED ACK, typed slot, and
 * token arbitration (Goal 0028 bound-task slice; adopted seam in Goal 0024).
 *
 * <p>A bound task is the JVM carrier owned by one bound Haskell thread (the
 * native threaded main): that fiber runs ONLY on its attached task, and the
 * attached task runs ONLY that fiber (see {@link BoundTaskEligibility} for
 * the two-way dispatch verdicts). While the bound task is inside a safe
 * native call it offers its capability to a helper; the helper runs eligible
 * unbound work and hands the capability back. This class is the transfer
 * record for that handoff; {@link BoundTaskHelper.Session} is the helper-side
 * session shape (finally-ACK plus terminal handback).
 *
 * <p>Epoch/phase transfer. {@link #offer} publishes one outstanding offer at a
 * monotonically increasing epoch (generation). {@link #bind} moves a live
 * offer to HELD for exactly one helper thread. {@link
 * #revokeOnNativeReturn} models the native call returning on the bound task:
 * before any helper bound (OFFERED) the generation is revoked and the phase
 * returns to IDLE, so a late helper bind or ACK with that generation
 * refuses; while a helper holds the capability (HELD) the return is recorded
 * as return-pending and the helper's ACK is still required. {@link #ack} is
 * the helper-finally RELEASED ACK: explicit, generation-checked, and
 * exactly-once per generation.
 *
 * <p>{@code carrier == null} is never an ACK. Release is the explicit {@link
 * Phase#RELEASED} transition from {@link #ack} only; observing an unbound
 * carrier (via {@link #noteUnbound}) changes no phase and releases nothing.
 * There is deliberately no method that infers release from carrier state.
 *
 * <p>Typed slot. The transfer carries at most one {@link Slot}: the SAME
 * concrete {@link NativeRequest} object the lane parked (not a copy, not a
 * per-slot wrapper), installed once, identity-matched at arbitration, with
 * ONE authoritative settled state (the request's own latch). BOUND-owned work
 * is selected to the task slot INSTEAD OF the common queue; there is no
 * second waiter registry (the bound-task lane operates directly on the task
 * slot). Pool-death handling consults {@link #poolDeathAffects}: it fails
 * POOL-owned slots only and must never fail BOUND-owned work (integrator
 * wires this into {@code SafeIoOps.workerDied}).
 *
 * <p>Slot lifecycle is independent of capability transfer. {@link
 * #revokeOnNativeReturn}, {@link #ack}, and {@link #offer} never clear the
 * slot: the SAME request stays alive through native return, helper-finally
 * ACK, and even the next offer, until explicit OWNER settlement/wake-apply
 * via {@link #clearSlotOnOwnerWake}. A normal nativeReturn -&gt;
 * finally-ACK -&gt; reacquire/arbitrate sequence keeps its completion
 * (post-ACK arbitration wins); clearing on ACK would lose it. Reuse while an
 * old request is unsettled is prevented: {@link #installSlot} refuses while
 * any slot is installed, settled or not.
 *
 * <p>Token arbitration. {@link #tryArbitrate} keeps the fiber's {@code
 * waitToken} through owner arbitration: the winning completion never clears
 * it (the owner wake-apply does), and exactly one completion wins per request
 * (the request's settled-once latch under {@link RtsLock#LOCK}, decided
 * atomically with the slot identity check). The lease is never consulted for
 * liveness at arbitration: the executor releases before posting, so a
 * released lease still arbitrates.
 *
 * <p>No live-owner stealing: {@link #bind} succeeds only from a live OFFERED
 * generation the bound task published when it released the capability. Binding
 * while the owner is live (IDLE, no offer), while HELD by another helper, or
 * with a revoked generation refuses without mutation.
 *
 * <p>B3 inline-budget shape (See Note [B3 Bound-ThrowTo Inline Budget] in
 * {@link ThrowToWaitIndex}; See Note [B3 Bound-Task Cold Outlining] below).
 *
 * <p>Note [B3 Bound-Task Cold Outlining]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * Every hot entry below ({@link #offer}, {@link #bind}, {@link #ack},
 * {@link #tryArbitrate}, {@link #clearSlotOnOwnerWake}, {@link #installSlot},
 * lane {@code link}/{@code cancel}/{@code afterWake}) keeps zero string
 * concatenation: all refusal builders live in the cold {@code failNull} /
 * {@code failState} / lane-refusal helpers out of line, so the hot entries
 * stay compact and inlinable under the HotSpot C2 325B budget. Messages and
 * verdicts are byte-identical to the pre-B3 inline shape; only code layout
 * changed. JMM/lock ordering is untouched (task monitor leaf, RtsLock outer).
 *
 * <p>Locks: the private task monitor guards phase/epoch/slot/carrier/
 * return-pending and is a LEAF — code holding it takes no other lock and
 * never waits (no park/wait/sleep/join under it, under {@link RtsLock#LOCK},
 * or under a segment monitor). Settlement lives on the request under {@link
 * RtsLock#LOCK} following the lane convention. Lifecycle/settlement
 * atomicity ({@link #tryArbitrate}, {@link #clearSlotOnOwnerWake}) holds
 * {@code RtsLock -&gt; task monitor} (RtsLock outer, monitor inner): the one
 * frozen ordering, consistent with eligibility verdicts evaluated under
 * RtsLock. Capability transfer ({@link #offer}, {@link #bind}, {@link
 * #revokeOnNativeReturn}, {@link #ack}) holds the task monitor alone and never
 * touches slot/settled; settled reads hold RtsLock alone. {@code task monitor
 * -&gt; RtsLock} never happens. Native metadata is copied under the locks and
 * never held across a downcall.
 */
public final class BoundTask {
  /** Explicit slot ownership: bound-task work vs pool work. Never a boolean. */
  public enum OwnerKind {
    /** Work owned by the bound task; pool death must never fail it. */
    BOUND,
    /** Work owned by a shared pool; pool death may fail it loudly. */
    POOL
  }

  /** Transfer phase for the current epoch. */
  public enum Phase {
    /** No outstanding offer; the owner is live on its task. */
    IDLE,
    /** Offer published; the bound task is in native code, no helper yet. */
    OFFERED,
    /** One helper holds the capability for this generation. */
    HELD,
    /** Helper finally-ACK applied; terminal for this generation. */
    RELEASED
  }

  /**
   * The typed native-request view shared by every lane that parks through a
   * bound-task slot (adopted BOUND REQUEST seam).
   *
   * <p>Identity ({@link #owner}, {@link #fiber}, {@link #token}, {@link
   * #lease}) is fixed before publication: concrete requests hold it in final
   * fields assigned before the request is enqueued, linked, or installed, and
   * {@link Slot} validates the fixed identity plus token-waiter correspondence
   * at construction. The view is implemented DIRECTLY on the concrete request
   * objects (the integrator's {@code SafeIoOps.Request} and strerror task
   * adapters); a slot never wraps or copies the request.
   *
   * <p>Settlement ({@link #settled}, {@link #trySettle}) is the ONE
   * authoritative latch for the request, guarded by {@link RtsLock#LOCK}.
   * {@link #trySettle} is only the persistent false-&gt;true winner decision:
   * it performs no release, no result writes, no message posts, and no slot
   * clearing. Result recording and the winning settlement share the RtsLock
   * critical section on the completing path; arbitration order is RtsLock
   * -&gt; task monitor.
   */
  public interface NativeRequest {
    /** Explicit ownership of this request (BOUND vs POOL). Fixed pre-publication. */
    OwnerKind owner();

    /** The parked fiber. Fixed pre-publication. */
    Fiber fiber();

    /** The linked park token. Fixed pre-publication. */
    WaitEdge token();

    /**
     * The storage pin in the lane's representation ({@link NativeOpLease} for
     * fd lanes, a span-only {@link NativeOpLease} from {@link
     * NativeOpLease#acquireSpan} for the strerror lane), or null when the
     * lane carries no lease. Fixed pre-publication; never required to be
     * still active at owner arbitration.
     */
    NativeOpLease lease();

    /** True once a completion won settlement for this request. Guard: RtsLock. */
    boolean settled();

    /**
     * Atomically settle this request if unsettled. Returns true exactly for
     * the one false-&gt;true winner; every other call returns false without
     * mutation. Guard: RtsLock (callers invoke under RtsLock; reentrant-safe).
     * Performs no release, no writes, no posts, no clearing.
     */
    boolean trySettle();
  }

  /**
   * The typed slot for one transfer generation: the SAME concrete {@link
   * NativeRequest} the lane links, stored directly with no separate
   * owner/token/lease/settled fields. Every accessor delegates to the
   * request, so slot identity, request identity, and settlement are one.
   */
  public static final class Slot {
    private final NativeRequest request;

    /**
     * Publish {@code request} as a slot, validating its fixed identity
     * pre-publication: owner, fiber, and token must be present, and the
     * token's waiter must be the request fiber (exact waiter correspondence).
     * An already-settled request may be published (its re-arbitration loses);
     * the lease is never liveness-checked here or at arbitration.
     *
     * @param request the lane's concrete request (non-null; identity fixed)
     */
    public Slot(NativeRequest request) {
      if (request == null) {
        throw failNull("BoundTask.Slot request");
      }
      if (request.owner() == null) {
        throw failState("BoundTask.Slot: request owner not fixed before publication");
      }
      if (request.fiber() == null) {
        throw failState("BoundTask.Slot: request fiber not fixed before publication");
      }
      WaitEdge token = request.token();
      if (token == null) {
        throw failState("BoundTask.Slot: request token not fixed before publication");
      }
      if (token.waiter != request.fiber()) {
        throw failState("BoundTask.Slot: token waiter is not the request fiber");
      }
      this.request = request;
    }

    /** The lane's concrete request (identity: the SAME object the lane parked). */
    public NativeRequest request() {
      return request;
    }

    /** Explicit ownership of this request. */
    public OwnerKind owner() {
      return request.owner();
    }

    /** The parked fiber. */
    public Fiber fiber() {
      return request.fiber();
    }

    /** The linked park token. */
    public WaitEdge token() {
      return request.token();
    }

    /** True when this request carries a storage pin. */
    public boolean hasLease() {
      return request.lease() != null;
    }

    /**
     * The storage pin. Refuses when the request carries no lease (caller bug;
     * the lease is fixed at publication).
     */
    public NativeOpLease lease() {
      NativeOpLease l = request.lease();
      if (l == null) {
        throw failState("BoundTask.Slot carries no lease");
      }
      return l;
    }
  }

  /**
   * SAFE bound-task lane and {@link Blocker}. Safe foreign waits are
   * non-interruptible: cancel of a live linked waiter reports {@link
   * CancelResult#NOT_INTERRUPTIBLE} and the request stays queued; settled or
   * absent reports {@link CancelResult#LOST}; {@link #afterWake} unlinks
   * exactly at owner wake-apply. Per-lane declaration only: no global
   * interruptibility predicate is introduced or consulted here.
   *
   * <p>Single-home settlement: this lane operates directly on its task's
   * {@link Slot} — the SAME concrete request object installed via {@link
   * BoundTask#installSlot}, with ONE authoritative settled state on the
   * request itself. There is no second waiter registry: BOUND-owned work is
   * selected to the task slot INSTEAD OF the common queue. The submit handoff
   * IS {@link BoundTask#installSlot} before {@link Fiber#park}; {@link #link}
   * verifies the installed slot's request/fiber/token triple against the
   * parking fiber and edge (validating only, never settling, so link order
   * relative to arbitration cannot create a second winner) and records
   * nothing further. {@link #afterWake} clears the task slot via {@link
   * BoundTask#clearSlotOnOwnerWake} exactly at owner wake-apply.
   */
  public static final class BoundTaskLane implements Blocker {
    private final BoundTask task;

    /**
     * @param task the bound task whose slot is this lane's single home (non-null)
     */
    public BoundTaskLane(BoundTask task) {
      if (task == null) {
        throw failNull("BoundTaskLane task");
      }
      this.task = task;
    }

    /** This lane's task (the slot home). */
    public BoundTask task() {
      return task;
    }

    @Override
    public Interruptibility interruptibility() {
      return Interruptibility.UNINTERRUPTIBLE;
    }

    @Override
    public void link(Fiber fiber, WaitEdge edge) {
      if (fiber == null) {
        throw failNull("BoundTaskLane.link fiber");
      }
      if (edge == null) {
        throw failNull("BoundTaskLane.link edge");
      }
      // Caller holds RtsLock; task.slot() takes the task monitor
      // (RtsLock -> monitor, the frozen order).
      Slot s = task.slot();
      if (s == null) {
        throw failState("BoundTaskLane.link without an installed task slot");
      }
      if (s.token() != edge) {
        throw failState("BoundTaskLane.link token is not the installed slot token");
      }
      if (s.fiber() != fiber) {
        throw failState("BoundTaskLane.link fiber is not the installed request fiber");
      }
      if (edge.waiter != fiber) {
        throw failState("BoundTaskLane.link edge waiter is not the parking fiber");
      }
      if (edge.resource != this) {
        throw failState("BoundTaskLane.link edge resource is not this lane");
      }
      // The slot IS the record: nothing further to register (no second waiter
      // registry), and link never settles (one winner either order).
    }

    @Override
    public CancelResult cancel(Fiber fiber, Object token) {
      // B3: a token naming a different waiter refuses without taking any
      // lock (waiter is fixed at publication; no mutation is skipped: the
      // locked path below returns LOST for this shape too).
      if (token instanceof WaitEdge edge && edge.waiter != fiber) {
        return CancelResult.LOST;
      }
      synchronized (RtsLock.LOCK) {
        Slot s = task.slot();
        if (s == null || s.token() != token) {
          return CancelResult.LOST;
        }
        if (token instanceof WaitEdge edge) {
          if (edge.waiter != fiber) {
            return CancelResult.LOST;
          }
        } else if (fiber == null) {
          return CancelResult.LOST;
        }
        if (s.request().settled()) {
          return CancelResult.LOST;
        }
        return CancelResult.NOT_INTERRUPTIBLE;
      }
    }

    @Override
    public void afterWake(Fiber fiber, Object token) {
      // Caller holds RtsLock (owner wake-apply). Match exactly, then clear
      // the task slot via the explicit owner path (RtsLock -> monitor).
      // B3: a token naming a different waiter returns without taking the
      // task monitor (the locked path below would return the same way).
      if (token instanceof WaitEdge edge && edge.waiter != fiber) {
        return;
      }
      Slot s = task.slot();
      if (s == null || s.token() != token) {
        return;
      }
      if (token instanceof WaitEdge edge) {
        if (edge.waiter != fiber) {
          return;
        }
        task.clearSlotOnOwnerWake(s, edge);
      }
    }
  }

  /** Task monitor: leaf guard for phase/epoch/slot/carrier/return-pending. Never waited under. */
  private final Object monitor = new Object();

  private Fiber boundFiber;
  private Thread boundCarrier;
  private long epoch;
  private Phase phase = Phase.IDLE;
  private Thread helperCarrier;
  private boolean returnPending;
  private Slot slot;
  /** Bound-carrier dispatch-loop claim: exactly one loop entry ever (no double action). */
  private boolean carrierLoopClaimed;
  /** Carrier wake generation; bumped by {@link #signalCarrier} on every signal. */
  private long carrierSignalGeneration;

  /** Unattached transfer record; {@link #attach} binds it to one fiber and task. */
  public BoundTask() {}

  /**
   * Attach one OS-bound fiber to its task carrier. One-shot: a second attach
   * refuses. The fiber must be OS-bound ({@code osBound}) and live (not
   * DONE); flag mismatches
   * refuse loudly here as mechanics, but no pthread/TLS identity proof is
   * claimed (that matrix runs after coordinator wiring).
   */
  public void attach(Fiber fiber, Thread task) {
    if (fiber == null) {
      throw failNull("BoundTask.attach fiber");
    }
    if (task == null) {
      throw failNull("BoundTask.attach task");
    }
    synchronized (monitor) {
      if (boundFiber != null) {
        throw failState("BoundTask.attach: already attached");
      }
      if (!fiber.osBound) {
        throw failState("BoundTask.attach: fiber is not OS-bound");
      }
      if (fiber.state == FiberState.DONE) {
        throw failState("BoundTask.attach: fiber is DONE");
      }
      boundFiber = fiber;
      boundCarrier = task;
    }
  }

  /** The attached bound fiber, or null before {@link #attach}. */
  public Fiber boundFiber() {
    synchronized (monitor) {
      return boundFiber;
    }
  }

  /** The attached task carrier, or null before {@link #attach}. */
  public Thread boundCarrier() {
    synchronized (monitor) {
      return boundCarrier;
    }
  }

  /**
   * Detach the bound fiber (fail-closed cleanup, INV-FFI-002): only the
   * attached carrier may detach itself, only with no transfer outstanding
   * (OFFERED/HELD must revoke/ACK first) and no installed slot (the owner
   * wake-apply clears it first). On success the fiber's {@code osBound}
   * binding is dropped and the task returns to a clean IDLE (epoch kept, so
   * generations stay monotonic). Every refusal is without mutation.
   */
  public boolean detach(Thread carrier) {
    if (carrier == null) {
      throw failNull("BoundTask.detach carrier");
    }
    synchronized (monitor) {
      if (carrier != boundCarrier) {
        return false;
      }
      if (phase == Phase.OFFERED || phase == Phase.HELD || slot != null) {
        return false;
      }
      clearBoundLocked();
      return true;
    }
  }

  /**
   * Dead-carrier cleanup: when the attached carrier thread has TERMINATED
   * (an unstarted or live carrier is never "dead"), detach exactly as
   * {@link #detach} would on success -- subject to the same outstanding
   * transfer / installed-slot refusals, without mutation. Returns true iff
   * the association was cleared.
   */
  public boolean detachIfCarrierDead() {
    synchronized (monitor) {
      if (boundCarrier == null || boundCarrier.getState() != Thread.State.TERMINATED) {
        return false;
      }
      if (phase == Phase.OFFERED || phase == Phase.HELD || slot != null) {
        return false;
      }
      clearBoundLocked();
      return true;
    }
  }

  /** Clear the association; caller holds {@code monitor} and has refused outstanding work. */
  private void clearBoundLocked() {
    if (boundFiber != null) {
      boundFiber.osBound = false;
    }
    boundFiber = null;
    boundCarrier = null;
    helperCarrier = null;
    returnPending = false;
    phase = Phase.IDLE;
  }

  /**
   * Composed carrier proof for {@code isCurrentThreadBound#}: true exactly
   * when {@code fiber} is the attached bound fiber, still flagged {@code
   * osBound}, and {@code thread} is its attached carrier. Unlike the
   * flag-only read, a flagged fiber naming any other thread -- or any
   * other fiber on the carrier -- answers false. Nulls refuse loudly.
   */
  public boolean isCurrentThreadBound(Fiber fiber, Thread thread) {
    if (fiber == null) {
      throw failNull("BoundTask.isCurrentThreadBound fiber");
    }
    if (thread == null) {
      throw failNull("BoundTask.isCurrentThreadBound thread");
    }
    synchronized (monitor) {
      return fiber == boundFiber && fiber.osBound && thread == boundCarrier;
    }
  }

  /**
   * True exactly when {@code thread} is the attached bound carrier. The
   * affinity ground truth for safe-FFI reentry: only this carrier may take
   * the owner path ({@link #reenterOnBoundCarrier}); every other thread is a
   * helper candidate ({@link #bind}) or a stranger. Null refuses loudly.
   */
  public boolean isBoundCarrier(Thread thread) {
    if (thread == null) {
      throw failNull("BoundTask.isBoundCarrier thread");
    }
    synchronized (monitor) {
      return thread == boundCarrier;
    }
  }

  /**
   * Claim the bound-carrier dispatch loop for this task, exactly once:
   * the first entry wins and every later entry (concurrent or sequential,
   * on any thread) refuses without mutation, so the bound child action
   * can never be dispatched twice. Guard: task monitor (leaf).
   */
  boolean tryClaimCarrierLoop() {
    synchronized (monitor) {
      if (carrierLoopClaimed) {
        return false;
      }
      carrierLoopClaimed = true;
      return true;
    }
  }

  /** Current carrier-signal generation (see {@link #awaitCarrierSignal(long)}). */
  long carrierSignalGeneration() {
    synchronized (monitor) {
      return carrierSignalGeneration;
    }
  }

  /**
   * Signal the bound carrier that runnable state may have changed (bound
   * fiber enqueued/stashed, a capability dispatch marker freed, or
   * scheduler shutdown). Package-internal wake only: a Java interrupt of
   * the carrier is never Haskell delivery (INV-RTS-001); throwTo and
   * wakes still reach the fiber exclusively through the scheduler inbox /
   * run-queue mechanics. Caller may hold {@link RtsLock#LOCK}
   * (RtsLock -&gt; monitor, the frozen order).
   */
  void signalCarrier() {
    synchronized (monitor) {
      carrierSignalGeneration++;
      monitor.notifyAll();
    }
  }

  /**
   * Wait for a carrier signal newer than {@code generation}, returning at
   * once when one already arrived (lost-wakeup-free against a signal
   * racing the caller's queue check, which snapshots the generation
   * first). A carrier interrupt is consumed here as a spurious wake --
   * the dispatch loop re-checks all condition state under {@link
   * RtsLock#LOCK} after every return and re-waits; it delivers nothing.
   */
  void awaitCarrierSignal(long generation) {
    synchronized (monitor) {
      // Spurious wakeups re-wait here: only a generation change (or an
      // interrupt, consumed for the caller's re-check) leaves the wait.
      while (carrierSignalGeneration == generation) {
        try {
          monitor.wait();
        } catch (InterruptedException e) {
          Thread.interrupted();
          return;
        }
      }
    }
  }

  /**
   * Atomically adopt the live OFFERED generation, or -1 when no offer is
   * outstanding. One monitor section: a racing bind, revoke, ACK, or fresh
   * offer can never leak a HELD/foreign/revoked generation into the
   * adopter (the phase/epoch/isLive multi-read shape could).
   */
  long adoptOfferedGeneration() {
    synchronized (monitor) {
      return phase == Phase.OFFERED ? epoch : -1L;
    }
  }

  /** Current phase. */
  public Phase phase() {
    synchronized (monitor) {
      return phase;
    }
  }

  /** Current epoch (0 before the first offer). */
  public long epoch() {
    synchronized (monitor) {
      return epoch;
    }
  }

  /**
   * True exactly when {@code generation} is the live outstanding transfer
   * (current epoch in OFFERED or HELD). Revoked, ACKed, and future
   * generations are not live.
   */
  public boolean isLive(long generation) {
    synchronized (monitor) {
      return generation == epoch && (phase == Phase.OFFERED || phase == Phase.HELD);
    }
  }

  /**
   * Publish one transfer offer: the bound task is entering native code and
   * releases its capability. Allowed from IDLE (fresh) and RELEASED (after
   * the previous generation's ACK); each offer bumps the epoch. Never clears
   * the slot: an unsettled prior request stays installed until explicit owner
   * clear, and {@link #installSlot} refuses reuse while it does.
   *
   * @return the new live generation
   * @throws IllegalStateException when unattached or a transfer is outstanding
   */
  public long offer() {
    synchronized (monitor) {
      if (boundFiber == null) {
        throw failState("BoundTask.offer: not attached");
      }
      if (phase == Phase.OFFERED || phase == Phase.HELD) {
        throw failState("BoundTask.offer: transfer already outstanding");
      }
      epoch++;
      phase = Phase.OFFERED;
      helperCarrier = null;
      returnPending = false;
      return epoch;
    }
  }

  /**
   * Bind one helper to a live OFFERED generation (HELD). Refuses without
   * mutation when the generation is not live (revoked, ACKed, or foreign),
   * when the phase is not OFFERED (no stealing from a live owner in IDLE or
   * from another helper in HELD), when {@code helper} is the bound carrier
   * itself (self-bind would alias owner and helper; reentry returns through
   * the owner path), or when {@code helper} is null.
   */
  public boolean bind(long generation, Thread helper) {
    if (helper == null) {
      throw failNull("BoundTask.bind helper");
    }
    synchronized (monitor) {
      // Affinity: the bound carrier never binds its own offer as a helper.
      if (helper == boundCarrier) {
        return false;
      }
      if (generation != epoch || phase != Phase.OFFERED) {
        return false;
      }
      phase = Phase.HELD;
      helperCarrier = helper;
      return true;
    }
  }

  /** The bound helper carrier, or null when none is bound. */
  public Thread helperCarrier() {
    synchronized (monitor) {
      return helperCarrier;
    }
  }

  /**
   * Record that the helper carrier unbound (the capability's carrier went
   * null). Phase-preserving by design: an unbound carrier is NOT an ACK and
   * releases nothing. Idempotent.
   */
  public void noteUnbound() {
    synchronized (monitor) {
      helperCarrier = null;
    }
  }

  /**
   * Model the bound task's native call returning. From OFFERED (return
   * before bind) the generation is revoked and the phase returns to IDLE:
   * returns true, and every later bind/ACK with that generation refuses.
   * From HELD the return is recorded as return-pending (the helper's ACK is
   * still required to free the capability): returns false. From IDLE or
   * RELEASED there is no outstanding transfer: no-op, returns false. Never
   * clears the slot: a revoked-but-unsettled request stays installed for
   * post-revoke arbitration until explicit owner clear.
   */
  public boolean revokeOnNativeReturn() {
    synchronized (monitor) {
      if (phase == Phase.OFFERED) {
        phase = Phase.IDLE;
        return true;
      }
      if (phase == Phase.HELD) {
        returnPending = true;
        return false;
      }
      return false;
    }
  }

  /**
   * Safe-FFI reentry gate: a safe foreign call that calls back into Haskell
   * lands on the bound carrier while an offer may be outstanding. Only the
   * attached bound carrier may take this path (foreign callers refuse without
   * mutation); the generation accounting mirrors {@link #revokeOnNativeReturn}
   * exactly: OFFERED is absorbed back to IDLE (returns true; the offer is dead
   * for late bind/ACK), HELD arms return-pending (returns false; the helper's
   * ACK is still required), IDLE and RELEASED are no-ops (false). Never clears
   * the slot: a revoked-but-unsettled request stays installed for post-revoke
   * arbitration until explicit owner clear.
   */
  public boolean reenterOnBoundCarrier(Thread caller) {
    if (caller == null) {
      throw failNull("BoundTask.reenterOnBoundCarrier caller");
    }
    synchronized (monitor) {
      if (caller != boundCarrier) {
        return false;
      }
      if (phase == Phase.OFFERED) {
        phase = Phase.IDLE;
        return true;
      }
      if (phase == Phase.HELD) {
        returnPending = true;
        return false;
      }
      return false;
    }
  }

  /** True when the native call returned while a helper held the capability. */
  public boolean isReturnPending() {
    synchronized (monitor) {
      return returnPending;
    }
  }

  /**
   * The helper-finally RELEASED ACK for a live HELD generation: exactly-once
   * per generation. On success the phase moves to RELEASED and the helper
   * carrier is cleared; the slot is KEPT (capability transfer is independent
   * of request settlement — post-ACK arbitration still wins). Refuses without
   * mutation on a stale, revoked, or foreign generation, a non-HELD phase, or
   * a second ACK.
   */
  public boolean ack(long generation) {
    synchronized (monitor) {
      if (generation != epoch || phase != Phase.HELD) {
        return false;
      }
      phase = Phase.RELEASED;
      helperCarrier = null;
      return true;
    }
  }

  /**
   * True exactly after the explicit {@link #ack} transition. Never derived
   * from carrier state: see {@link #noteUnbound}.
   */
  public boolean isReleased() {
    synchronized (monitor) {
      return phase == Phase.RELEASED;
    }
  }

  /**
   * Install the generation's typed slot (the lane's SAME concrete request).
   * Allowed once per live generation in OFFERED or HELD. The request's fixed
   * identity was validated pre-publication by the {@link Slot} constructor;
   * install consults no further state (in particular never lease liveness:
   * the executor may release before posting). Refuses while any slot is
   * installed — settled or not — so an old request must be cleared via {@link
   * #clearSlotOnOwnerWake} after owner settlement before reuse.
   *
   * @throws IllegalStateException when no generation is live or a slot is
   *     already installed
   */
  public void installSlot(Slot s) {
    if (s == null) {
      throw failNull("BoundTask.installSlot slot");
    }
    synchronized (monitor) {
      if (phase != Phase.OFFERED && phase != Phase.HELD) {
        throw failState("BoundTask.installSlot: no live generation");
      }
      if (slot != null) {
        throw failState("BoundTask.installSlot: slot already installed");
      }
      slot = s;
    }
  }

  /** The installed slot, or null when none is installed. */
  public Slot slot() {
    synchronized (monitor) {
      return slot;
    }
  }

  /**
   * Pool-death predicate for the integrator's {@code SafeIoOps.workerDied}:
   * pool death fails POOL-owned slots only and must never fail BOUND-owned
   * work. Pure: no locks, no mutation.
   */
  public static boolean poolDeathAffects(Slot s) {
    if (s == null) {
      throw failNull("BoundTask.poolDeathAffects slot");
    }
    return s.owner() == OwnerKind.POOL;
  }

  /**
   * Owner-side token arbitration: exactly one completion wins per request.
   * Wins (returns true) exactly when {@code s} is the installed slot, {@code
   * token} is its linked token identity, and the request's {@link
   * NativeRequest#trySettle} flips false-&gt;true. Every other case (foreign
   * slot, token mismatch, already settled — including a NEW slot on the SAME
   * settled request) loses without mutation. Atomic under {@code RtsLock
   * -&gt; task monitor}: the installed-slot check and the settle are one
   * critical section, so no ACK/revoke/offer can invalidate the slot between
   * check and settlement (and those paths never touch the slot in any case).
   * Independent of capability phase and of lease liveness: post-ACK,
   * post-revoke, and post-release arbitration win while the slot stays
   * installed and unsettled. The winner never clears the fiber's {@code
   * waitToken}: it stays through owner arbitration and is cleared only at
   * owner wake-apply.
   */
  public boolean tryArbitrate(Slot s, WaitEdge token) {
    if (s == null) {
      throw failNull("BoundTask.tryArbitrate slot");
    }
    if (token == null) {
      throw failNull("BoundTask.tryArbitrate token");
    }
    synchronized (RtsLock.LOCK) {
      synchronized (monitor) {
        if (slot != s) {
          return false;
        }
        if (s.token() != token) {
          return false;
        }
        // The request latch decides: only the persistent false->true flip
        // wins (reentrant RtsLock; no release/writes/posts/clearing inside).
        return s.request().trySettle();
      }
    }
  }

  /**
   * Owner-side slot release: clears the installed slot after its completion
   * won arbitration and the owner applied the wake (unlinked the waiter).
   * Succeeds only when {@code s} is the installed slot, its request is
   * settled, and {@code token} is its linked token identity; otherwise
   * refuses without mutation (foreign slot, token mismatch, unsettled, or
   * already cleared). The ONLY path that clears the slot; capability
   * ACK/revoke/offer never clear it. Atomic under {@code RtsLock -&gt; task
   * monitor}, the same frozen ordering as {@link #tryArbitrate}.
   */
  public boolean clearSlotOnOwnerWake(Slot s, WaitEdge token) {
    if (s == null) {
      throw failNull("BoundTask.clearSlotOnOwnerWake slot");
    }
    if (token == null) {
      throw failNull("BoundTask.clearSlotOnOwnerWake token");
    }
    synchronized (RtsLock.LOCK) {
      synchronized (monitor) {
        if (slot != s) {
          return false;
        }
        if (!s.request().settled() || s.token() != token) {
          return false;
        }
        slot = null;
        return true;
      }
    }
  }

  /** True once a completion won arbitration for {@code s}'s request. */
  public static boolean isSettled(Slot s) {
    if (s == null) {
      throw failNull("BoundTask.isSettled slot");
    }
    synchronized (RtsLock.LOCK) {
      return s.request().settled();
    }
  }

  /**
   * Cold null-refusal builder (See Note [B3 Bound-Task Cold Outlining]).
   * Never returns normally.
   */
  private static NullPointerException failNull(String message) {
    return new NullPointerException(message);
  }

  /**
   * Cold state-refusal builder (See Note [B3 Bound-Task Cold Outlining]).
   * Never returns normally.
   */
  private static IllegalStateException failState(String message) {
    return new IllegalStateException(message);
  }
}
