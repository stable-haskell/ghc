// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.MethodHandles;
import java.lang.invoke.VarHandle;

/**
 * An updatable thunk (Goal 0006; ADR 0013).
 *
 * <p>States are only {@link #UNEVALUATED}, {@link #BLACKHOLE} and
 * {@link #INDIRECTION}. Claim is a CAS; the result is published with a
 * release store on the state after plain payload writes. Observers acquire
 * the state before reading the payload.
 *
 * <p>{@link #info} is the entry descriptor ({@link Abi#THUNK}); its
 * {@link Info#code} runs the body once the thunk is claimed. An UPDATE frame
 * ({@link ThunkUpdate}) publishes the indirection before returning to the
 * caller.
 */
public final class Thunk {
  public static final int UNEVALUATED = 0;
  public static final int BLACKHOLE = 1;
  public static final int INDIRECTION = 2;

  private static final VarHandle STATE;

  static {
    try {
      STATE = MethodHandles.lookup().findVarHandle(Thunk.class, "state", int.class);
    } catch (ReflectiveOperationException e) {
      throw new ExceptionInInitializerError(e);
    }
  }

  /** Entry descriptor; kind {@link Abi#THUNK}. */
  public final Info info;

  private int state;
  private Object payload;

  public Thunk(Info info) {
    if (info == null || info.kind != Abi.THUNK || info.code == null) {
      throw new IllegalArgumentException("thunk requires a THUNK Info with a Code");
    }
    this.info = info;
    this.state = UNEVALUATED;
  }

  /** Acquire-read the state. */
  public int stateAcquire() {
    return (int) STATE.getAcquire(this);
  }

  /** The indirectee after a successful publish; null otherwise. */
  public Object payload() {
    return payload;
  }

  /**
   * Publish {@code value} as the thunk's result. Caller must be the claim
   * owner. Payload is written plain; state is release-published as
   * {@link #INDIRECTION}.
   */
  public void publish(Object value) {
    payload = value;
    STATE.setRelease(this, INDIRECTION);
  }

  /**
   * Test plant: force {@link #BLACKHOLE} without a claim owner, so re-entry
   * exercises the missing-wait fault until the wait abstraction lands.
   */
  void plantBlackHoleForTest() {
    STATE.set(this, BLACKHOLE);
  }

  /**
   * Enter this thunk on {@code f}. Convention: the thunk reference is in
   * {@code f.r[0]} on {@link Abi#ENTER}. Returns the next dispatcher status.
   */
  public int enter(Fiber f) {
    int s = (int) STATE.getAcquire(this);
    if (s == INDIRECTION) {
      f.r[0] = payload;
      return Abi.RETURN;
    }
    if (s == BLACKHOLE) {
      // Deterministic waiter registration is a later Goal 0006 commit.
      return f.fault("black-hole re-entry: wait abstraction not yet installed");
    }
    if (!STATE.compareAndSet(this, UNEVALUATED, BLACKHOLE)) {
      // Lost the claim; retry enter (observer path or contending claim).
      return Abi.ENTER;
    }
    if (!f.reserve(0, 2)) {
      return Abi.FAULT;
    }
    f.pushR(this);
    f.pushInfo(ThunkUpdate.frame());
    f.r[0] = null;
    f.next = info;
    return Abi.CONTINUE;
  }
}
