// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Classified wait-edge descriptor (Goal 0010). Goal 0027 consumes these during
 * the HRP fixed point (HRP core pulled ahead of Goal 0012); this type only
 * records cancel-safe metadata.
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
  public final Object resource;
  public final Fiber waiter;
  /**
   * Legacy long field from Goal 0010. Not the W0.7 / WE-9 protocol token; the
   * token is {@link WaitEdge} object identity on {@link Fiber#waitToken}. Kept
   * for existing Goal 0010 edges; new park paths must not compare it.
   */
  public final long cancelToken;
  private volatile State state;

  public WaitEdge(Kind kind, EdgeClass edgeClass, Object resource, Fiber waiter, long cancelToken) {
    this.kind = kind;
    this.edgeClass = edgeClass;
    this.resource = resource;
    this.waiter = waiter;
    this.cancelToken = cancelToken;
    this.state = State.BLOCKED;
  }

  public State state() {
    return state;
  }

  /** CAS BLOCKED → AWAKE. Returns false if already awake or cancelled. */
  public boolean tryAwake() {
    synchronized (this) {
      if (state != State.BLOCKED) {
        return false;
      }
      state = State.AWAKE;
      return true;
    }
  }

  /** CAS BLOCKED → CANCELLED. Returns false if already settled. */
  public boolean tryCancel() {
    synchronized (this) {
      if (state != State.BLOCKED) {
        return false;
      }
      state = State.CANCELLED;
      return true;
    }
  }
}
