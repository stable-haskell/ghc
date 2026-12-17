// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Classified wait-edge descriptor (Goal 0010). Goal 0027 consumes these during
 * the HRP fixed point (HRP core pulled ahead of Goal 0012); this type only
 * records cancel-safe metadata.
 *
 * <p>W29F: {@link #tryAwake()} / {@link #tryCancel()} settle the {@link State}
 * with a {@link java.lang.invoke.VarHandle} {@code compareAndSet} instead of a
 * {@code synchronized (this)} monitor. The transition is still exactly-once
 * {@code BLOCKED -> AWAKE | CANCELLED} (same atomicity, same losers observe
 * {@code false}), but a contended wake no longer inflates a per-edge object
 * monitor. Object identity remains the {@code Fiber.waitToken} protocol token.
 *
 * <p>Retired Wave 29AD reuse (O2R-2 / Decision 5): a fiber-private edge
 * reused across {@code MVar} parks is UNSOUND here. The protocol token is
 * {@code WaitEdge} object identity on {@link Fiber#waitToken}, compared by
 * reference in owner applyWake; reusing the same object for the next park
 * makes a stale wake message from the previous park compare equal to the
 * live token, so the stale wake is applied instead of refused and counted.
 * Every {@code MVar} park mints a fresh edge (all blockers keep fresh
 * edges, no exceptions).
 *
 * <p>See Note [TVar Commit-to-Wake Lock Order and Watcher Census] in
 * {@link TVar}: this edge is the terminal node of the
 * {@code commitLock -> RtsLock -> edge} order (lock-free CAS settlement or a
 * release store already under {@link RtsLock#LOCK}, never a blocking lock).
 *
 * <p>B3 inline budget: See Note [B3 ThrowTo-Stm Inline Budget] in {@link
 * Stm}. Every settle path is already a single lock-free instruction (CAS or
 * release store) with no monitor, no box, and no cold leg to outline; this
 * file carries the anchor only.
 */
public final class WaitEdge {
  public enum Kind {
    STM_RETRY,
    TIMER,
    NIO,
    BOUND_PARK,
    STABLE_PTR,
    /** MVar take/put/read wait (Goal 0009 / WE-9). */
    MVAR,
    /** Black-hole update wait (WE-9 / W1.7). */
    BLACK_HOLE,
    /** throwTo sender blocked until the target acknowledges (WE-9 / W1.6). */
    THROWTO_SENDER,
    /** Row-specific SAFE strerror wait: rooted request on the strerror lane. */
    SAFE_STRERROR,
    /** waitRead# park on the fd-wait service (direction: read). */
    FD_READ,
    /** waitWrite# park on the fd-wait service (direction: write). */
    FD_WRITE,
    /** Interruptible F_OFD_SETLKW park on the OFD-wait service. */
    OFD_LOCK,
    /** An off-capability open request retains its caller until completion or cancellation. */
    SAFE_OPEN,
    /** Interruptible process wait (waitpid / waitForProcess) on the process-wait service. */
    PROCESS_WAIT,
    /** Safe/interruptible sem_wait park on the semaphore-wait service. */
    SEMAPHORE_WAIT,
    /** Signal delivery awaited by sigsuspend. */
    SIGNAL_WAIT,
    /** Calling fiber awaiting completion of a stable IO action on a bound carrier. */
    BOUND_ENTRY,
    /** Safe {@code dynamic} adjustor park: caller waits on a child fiber on its own scheduler. */
    SAFE_ADJUSTOR
  }

  public enum EdgeClass {
    /** Resource → waiter; traced only when the resource is independently marked. */
    RESOURCE_TO_WAITER,
    /** Physical field that must not justify semantic liveness alone. */
    ADMIN_ONLY
  }

  public enum State {
    BLOCKED,
    AWAKE,
    CANCELLED
  }

  public final Kind kind;
  public final EdgeClass edgeClass;
  /**
   * Park resource this edge waits on. Installed once at construction under
   * {@link RtsLock#LOCK} plus the parking resource monitor; never rearmed
   * (Wave 29AD reuse retired for O2R-2 — every park mints a fresh edge).
   */
  public Object resource;
  public final Fiber waiter;
  /**
   * Legacy long field from Goal 0010. Not the W0.7 / WE-9 protocol token; the
   * token is {@link WaitEdge} object identity on {@link Fiber#waitToken}. Kept
   * for existing Goal 0010 edges; new park paths must not compare it.
   */
  public long cancelToken;
  private volatile State state;

  private static final java.lang.invoke.VarHandle STATE;

  static {
    try {
      STATE =
          java.lang.invoke.MethodHandles.lookup()
              .findVarHandle(WaitEdge.class, "state", State.class);
    } catch (ReflectiveOperationException e) {
      throw new ExceptionInInitializerError(e);
    }
  }

  public WaitEdge(Kind kind, EdgeClass edgeClass, Object resource, Fiber waiter, long cancelToken) {
    // Fail closed on the identity fields: a null kind/class edge — or a
    // non-admin edge missing its waiter — would only fault far from its
    // park site. `resource` may be null (watch-less STM timeout parks
    // install their group after construction), and ADMIN_ONLY edges (such
    // as StableTable / BoundThread entries) carry no waiter fiber.
    this.kind = java.util.Objects.requireNonNull(kind, "WaitEdge kind");
    this.edgeClass = java.util.Objects.requireNonNull(edgeClass, "WaitEdge edgeClass");
    this.resource = resource;
    this.waiter = edgeClass == EdgeClass.ADMIN_ONLY
        ? waiter
        : java.util.Objects.requireNonNull(waiter, "WaitEdge waiter");
    this.cancelToken = cancelToken;
    this.state = State.BLOCKED;
  }

  public State state() {
    return state;
  }

  /** CAS BLOCKED → AWAKE. Returns false if already awake or cancelled. */
  public boolean tryAwake() {
    return STATE.compareAndSet(this, State.BLOCKED, State.AWAKE);
  }

  /**
   * Slot 7D: RtsLock-only settle {@code BLOCKED -> AWAKE} for {@link
   * Kind#MVAR} wakes (see {@link Scheduler#postHandoffWakeLocked}). The
   * caller holds {@link RtsLock#LOCK} and the bypass gate proved a live
   * MVar wait (a BLOCKED fiber, a matching token, an MVar blocker); every
   * MVar edge settle already runs under that same lock, so the CAS retry
   * loop in {@link #tryAwake} is pure overhead here — one release store
   * publishes the identical post-state. Not for races: any wake that can
   * lose to a concurrent cancel must keep {@link #tryAwake}.
   */
  void awakeUnderLock() {
    // Exactly-once settlement (see Note [Deadlock Raises Only At Idle] in
    // Scheduler): a single CAS attempt, never a blind store, so an edge a
    // concurrent cancel already settled CANCELLED can never resurrect to
    // AWAKE and apply a stale wake. Callers that proved BLOCKED under
    // RtsLock.LOCK observe the identical AWAKE post-state.
    STATE.compareAndSet(this, State.BLOCKED, State.AWAKE);
  }

  /** CAS BLOCKED → CANCELLED. Returns false if already settled. */
  public boolean tryCancel() {
    return STATE.compareAndSet(this, State.BLOCKED, State.CANCELLED);
  }
}
