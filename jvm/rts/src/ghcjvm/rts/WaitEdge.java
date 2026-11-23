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
 * <p>Wave 29AD: one narrow reuse exception — a fiber's {@code MVar} parks
 * reuse a single fiber-private edge ({@code Fiber.reusableMVarWaitEdge},
 * gated by an {@code inUse} flag, rearmed by {@link #resetForMVarReuse} and
 * detached by {@link #clearForMVarRelease}). Same-identity reuse is safe
 * here because every use validates the token against the live {@code
 * Fiber.waitToken} under {@link RtsLock#LOCK} at use time (a stale holder
 * reads the current token, never a stored one), each park emits at most one
 * wake message (consumed exactly once by the matching wake/cancel), and a
 * second park reuses the edge only after the first park's wake/cancel
 * detached it ({@code inUse == false}). All other blockers keep fresh edges.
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
    FD_WRITE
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
   * Wave 29AD: non-final for the fiber-private {@code MVar} edge reuse (see
   * the class note). Rearmed per park by {@link #resetForMVarReuse} and
   * detached by {@link #clearForMVarRelease}; always mutated under {@link
   * RtsLock#LOCK} plus the parking {@code MVar} monitor, so every use
   * observes a consistent park's values. All other blockers install theirs
   * once at construction and never mutate them.
   */
  public Object resource;
  public final Fiber waiter;
  /**
   * Legacy long field from Goal 0010. Not the W0.7 / WE-9 protocol token; the
   * token is {@link WaitEdge} object identity on {@link Fiber#waitToken}. Kept
   * for existing Goal 0010 edges; new park paths must not compare it.
   *
   * <p>Wave 29AD: non-final for the same reuse (a fresh monotonic sequence
   * per {@code MVar} park, mirroring the old per-park constructor value).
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
    this.kind = kind;
    this.edgeClass = edgeClass;
    this.resource = resource;
    this.waiter = waiter;
    this.cancelToken = cancelToken;
    this.state = State.BLOCKED;
  }

  /**
   * Wave 29AD: re-arm a released fiber-private {@code MVar} edge for one more
   * park (same identity, fresh resource/token, state back to {@link
   * State#BLOCKED}). The caller holds {@link RtsLock#LOCK} plus the parking
   * {@code MVar} monitor, and the edge is queued nowhere ({@code inUse} was
   * false); the release-store below pairs with the volatile state reads on
   * the next park's settle path.
   */
  void resetForMVarReuse(Object resource, long cancelToken) {
    this.resource = resource;
    this.cancelToken = cancelToken;
    STATE.setRelease(this, State.BLOCKED);
  }

  /**
   * Wave 29AD: detach a fiber-private {@code MVar} edge after its wake,
   * unlink, or cancel (the {@code MVar} reference must not outlive the
   * park — INV-HEAP-002). The settled state is left untouched until the next
   * {@link #resetForMVarReuse}; no live waiter can observe it (the waiter
   * queue and {@code Fiber.waitToken} no longer name this edge).
   */
  void clearForMVarRelease() {
    this.resource = null;
  }

  public State state() {
    return state;
  }

  /** CAS BLOCKED → AWAKE. Returns false if already awake or cancelled. */
  public boolean tryAwake() {
    return STATE.compareAndSet(this, State.BLOCKED, State.AWAKE);
  }

  /** CAS BLOCKED → CANCELLED. Returns false if already settled. */
  public boolean tryCancel() {
    return STATE.compareAndSet(this, State.BLOCKED, State.CANCELLED);
  }
}
