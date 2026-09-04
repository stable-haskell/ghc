// SPDX-License-Identifier: Apache-2.0
package ghcjvm.deadlock;

import ghcjvm.reachability.HeapObject;

/**
 * Resource-to-waiter relation from REACHABILITY-AND-GC.md §4/§5.
 * Not a STRONG heap edge: the wait-edge is followed only when the resource
 * is independently marked. {@link WaitState} is the atomic protocol that
 * {@link DeadlockPass} and {@link #tryWake()} compete on.
 */
public final class WaitRecord {
  private final String id;
  private final HeapObject resource;
  private final HeapObject fiber;
  private final HeapObject continuation;
  private final Delivery delivery;
  private final WaitState waitState;
  private boolean deadlockTaken;

  public WaitRecord(
      String id,
      HeapObject resource,
      HeapObject fiber,
      HeapObject continuation,
      Delivery delivery,
      WaitState waitState) {
    this.id = id;
    this.resource = resource;
    this.fiber = fiber;
    this.continuation = continuation;
    this.delivery = delivery;
    this.waitState = waitState;
  }

  public String id() {
    return id;
  }

  public HeapObject resource() {
    return resource;
  }

  public HeapObject fiber() {
    return fiber;
  }

  public HeapObject continuation() {
    return continuation;
  }

  public Delivery delivery() {
    return delivery;
  }

  public WaitState waitState() {
    return waitState;
  }

  public boolean deadlockTaken() {
    return deadlockTaken;
  }

  /**
   * Pass-side transition: claim the wait for blocked-indefinitely delivery.
   * Only a successful claim may offer {@link Delivery.Kind#BLOCKED_INDEFINITELY}.
   */
  public boolean takeDeadlock() {
    boolean ok = waitState.deadlock();
    if (ok) {
      deadlockTaken = true;
    }
    return ok;
  }

  /**
   * Mutator-side wakeup of this continuation. Competes with
   * {@link #takeDeadlock()} on the same {@link WaitState}.
   */
  public boolean tryWake() {
    if (!waitState.wake()) {
      return false;
    }
    delivery.offer(Delivery.Kind.WAKE);
    return true;
  }
}
