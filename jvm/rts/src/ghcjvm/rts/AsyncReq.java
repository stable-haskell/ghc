// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.MethodHandles;
import java.lang.invoke.VarHandle;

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
 *
 * <p>Note [Unboxed async claim state]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * The claim cell is a plain {@code volatile int} driven by a static {@link
 * VarHandle} instead of an {@code AtomicReference<State>} box. Every {@code
 * AsyncReq} construction path ({@link AsyncHarness#prepare}, the masked
 * slot, self-throw, inbox/death-drain requests) used to allocate two
 * objects — the request plus its claim box — on the async-delivery path;
 * the box is now zero bytes. The transition contract is unchanged: the
 * cell starts at {@code PENDING}, the three claim methods CAS exactly
 * {@code PENDING} to their terminal value with volatile semantics (the same
 * single-winner guarantee the reference CAS gave), and any second claim
 * fails closed returning {@code false}. Readers observe the enum through
 * the cached {@code STATES} table (never {@code State.values()}, which
 * would allocate per read); the stored ordinals only ever name the four
 * declared states, so the projection is total. INV-RTS-001 holds because no
 * Haskell scheduling state moved (the cell is still RTS-private, never a
 * Java interruption); INV-RTS-002 holds because the claim winners, the
 * delivery order, and the double-delivery faults are bit-for-bit the old
 * verdicts; INV-STACK-001..005 hold because the cell never carries stack
 * state. No new flags, no benchmark/symbol special-casing (INV-QUAL-006).
 */
public final class AsyncReq {
  /** Claim state for exactly-once raise / revoke / death release. */
  public enum State {
    PENDING,
    RAISED,
    REVOKED,
    RELEASED
  }

  /** Cached enum projection for the unboxed cell (see Note above). */
  private static final State[] STATES = State.values();

  private static final int ST_PENDING = 0;
  private static final int ST_RAISED = 1;
  private static final int ST_REVOKED = 2;
  private static final int ST_RELEASED = 3;

  private static final VarHandle STATE_HANDLE;

  static {
    try {
      STATE_HANDLE = MethodHandles.lookup().findVarHandle(AsyncReq.class, "state", int.class);
    } catch (ReflectiveOperationException e) {
      throw new ExceptionInInitializerError(e);
    }
  }

  public final long seq;
  public final HsException exception;
  public final String source;
  /** Throwing fiber when known (Scheduler {@code throwTo}); else null. */
  public final Fiber sender;
  /**
   * Target-generation stamp for posted throwTos (See Note [ThreadId
   * Lifetime Retirement] in {@link ThreadId}): the target's canonical
   * {@link ThreadId} holder captured under {@link RtsLock#LOCK} at post
   * time, written before the request is published (map put / owner post /
   * slot install) and read only at owner apply under the same lock. A
   * recycled shell installs a different holder object, so a stale stamp
   * can never match the replacement generation and the message is dropped
   * with a dead acknowledgement instead of delivering across a checkout.
   * Null on legacy unstamped requests (generic posts, self-throw), which
   * keep the pre-stamp apply behaviour. Never a semantic root: the stamp
   * names the target's own holder, reachable from the target fiber's memo
   * for exactly as long as the generation lives.
   */
  ThreadId targetGeneration;

  /** Unboxed claim cell: one of {@code ST_PENDING..ST_RELEASED} (see Note). */
  private volatile int state = ST_PENDING;

  public AsyncReq(long seq, HsException exception, String source) {
    this(seq, exception, source, null);
  }

  public AsyncReq(long seq, HsException exception, String source, Fiber sender) {
    if (exception == null) {
      throw new IllegalArgumentException(
          "async exception request #"
              .concat(Long.toString(seq))
              .concat(" from ")
              .concat(String.valueOf(source))
              .concat(" carries a null exception"));
    }
    this.seq = seq;
    this.exception = exception;
    this.source = source == null ? "" : source;
    this.sender = sender;
  }

  public State state() {
    return STATES[state];
  }

  /**
   * Wave B3: true while the claim cell is still PENDING. Unboxed {@code
   * int} comparison for hot paths ({@code Fiber#dropSettledMaskedSlot});
   * verdict-identical to {@code state() != State.PENDING} with no {@code
   * STATES} table load and no enum reference on the path.
   */
  boolean isPending() {
    return state == ST_PENDING;
  }

  /** True when this request has been claimed as RAISED. */
  public boolean delivered() {
    return state == ST_RAISED;
  }

  /** True when this request has been claimed as RELEASED (target death drain). */
  boolean released() {
    return state == ST_RELEASED;
  }

  /**
   * Claim PENDING→RAISED (target owner). Returns false if already claimed.
   * Preferred name for W1.6; {@link #markDelivered()} delegates here.
   */
  boolean claimRaised() {
    return STATE_HANDLE.compareAndSet(this, ST_PENDING, ST_RAISED);
  }

  /** Claim PENDING→REVOKED (sender's owner; Slice B). */
  boolean claimRevoked() {
    return STATE_HANDLE.compareAndSet(this, ST_PENDING, ST_REVOKED);
  }

  /** Claim PENDING→RELEASED (target death drain). */
  boolean claimReleased() {
    return STATE_HANDLE.compareAndSet(this, ST_PENDING, ST_RELEASED);
  }

  /** Mark delivered. Returns false if already delivered. Alias of {@link #claimRaised()}. */
  boolean markDelivered() {
    return claimRaised();
  }

  @Override
  public String toString() {
    return "#" + seq + " " + exception.tag() + " from " + source + " " + state();
  }
}
