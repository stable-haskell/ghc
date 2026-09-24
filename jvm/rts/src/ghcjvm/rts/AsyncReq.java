// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.concurrent.atomic.AtomicReference;

/**
 * One pending asynchronous exception request (Goal 0008 / W1.6).
 *
 * <p>Ordering on the target {@link Fiber}'s pending queue is LIFO (later
 * request raised first; RaiseAsync.c:523–524). Delivery claims exactly once
 * via CAS on {@link #state}; a second claim is a fault.
 *
 * <p>W1.6 DO-4 claim transitions (Slice A raises; Slice B revoke):
 *
 * <ul>
 *   <li>PENDING → RAISED — target's owner commits raise
 *   <li>PENDING → REVOKED — sender's owner (Slice B)
 *   <li>PENDING → RELEASED — target's owner death drain
 * </ul>
 */
public final class AsyncReq {
  /** Claim state for exactly-once raise / revoke / death release. */
  public enum State {
    PENDING,
    RAISED,
    REVOKED,
    RELEASED
  }

  public final long seq;
  public final HsException exception;
  public final String source;
  /** Throwing fiber when known (Scheduler {@code throwTo}); else null. */
  public final Fiber sender;

  private final AtomicReference<State> state = new AtomicReference<>(State.PENDING);

  public AsyncReq(long seq, HsException exception, String source) {
    this(seq, exception, source, null);
  }

  public AsyncReq(long seq, HsException exception, String source, Fiber sender) {
    if (exception == null) {
      throw new IllegalArgumentException("async exception");
    }
    this.seq = seq;
    this.exception = exception;
    this.source = source == null ? "" : source;
    this.sender = sender;
  }

  public State state() {
    return state.get();
  }

  /** True when this request has been claimed as RAISED. */
  public boolean delivered() {
    return state.get() == State.RAISED;
  }

  /**
   * Claim PENDING→RAISED (target owner). Returns false if already claimed.
   * Preferred name for W1.6; {@link #markDelivered()} delegates here.
   */
  boolean claimRaised() {
    return state.compareAndSet(State.PENDING, State.RAISED);
  }

  /** Claim PENDING→REVOKED (sender's owner; Slice B). */
  boolean claimRevoked() {
    return state.compareAndSet(State.PENDING, State.REVOKED);
  }

  /** Claim PENDING→RELEASED (target death drain). */
  boolean claimReleased() {
    return state.compareAndSet(State.PENDING, State.RELEASED);
  }

  /** Mark delivered. Returns false if already delivered. Alias of {@link #claimRaised()}. */
  boolean markDelivered() {
    return claimRaised();
  }

  @Override
  public String toString() {
    return "#" + seq + " " + exception.tag() + " from " + source + " " + state.get();
  }
}
