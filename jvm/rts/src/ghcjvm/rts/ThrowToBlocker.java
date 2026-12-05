// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * BlockedOnMsgThrowTo wait resource (W1.6 Slice B / design note §2 option a).
 *
 * <p>{@link #link} posts {@link MessageThrowTo} via {@link Waker#postToOwner}
 * after the sender is linked (OU-6). {@link #cancel} claims
 * {@link AsyncReq.State#PENDING}→{@link AsyncReq.State#REVOKED} on the
 * <em>sender's</em> owner path and never mutates the target's pending list.
 *
 * <p>Indexing, cancel granularity, and fence discipline:
 * See Note [ThrowTo wait-index protocol] in {@link ThrowToWaitIndex}.
 * B3 inline-budget shape (See Note [B3 Bound-ThrowTo Inline Budget] in
 * {@link ThrowToWaitIndex}; See Note [B3 ThrowTo-Stm Inline Budget] in
 * {@link Stm}: refusal allocation lives in the shared {@link #rejectNull}
 * builder, messages verbatim).
 */
public final class ThrowToBlocker implements Blocker {
  private final Scheduler scheduler;
  private final MessageThrowTo message;
  private final AsyncReq request;
  /**
   * When false, {@link #link} posts; owner sync path sets true beforehand.
   * Guard: {@link RtsLock#LOCK} (every link runs under it: {@link Fiber#park}
   * takes it inside this method, {@link #arrangePark} holds it across the
   * call). B3: a plain cell instead of an {@code AtomicBoolean} box — one
   * fewer object per throwTo registration and no volatile CAS on the
   * uncontended post; exactly-once follows from the same lock that orders
   * the park against the death drain.
   */
  private boolean posted;

  private volatile WaitEdge linkedEdge;

  /**
   * Cold refusal builder (See Note [B3 ThrowTo-Stm Inline Budget] in {@link
   * Stm}): the exception object lives out of line so hot entries pay zero
   * {@code new} on the success path. Message verbatim.
   */
  private static NullPointerException rejectNull(String what) {
    return new NullPointerException(what);
  }

  /**
   * @param postOnLink true for foreign/unbound (link → {@code postToOwner});
   *     false when the owner already enqueued synchronously
   */
  public ThrowToBlocker(
      Scheduler scheduler, MessageThrowTo message, AsyncReq request, boolean postOnLink) {
    if (scheduler == null || message == null) {
      throw rejectNull("ThrowToBlocker");
    }
    this.scheduler = scheduler;
    this.message = message;
    this.request = request;
    this.posted = !postOnLink;
  }

  public Fiber target() {
    return message.target();
  }

  /** Owning scheduler that holds this blocker's wait-index edge. */
  Scheduler owner() {
    return scheduler;
  }

  public AsyncReq request() {
    return request;
  }

  public MessageThrowTo message() {
    return message;
  }

  @Override
  public Interruptibility interruptibility() {
    return Interruptibility.INTERRUPTIBLE;
  }

  @Override
  public void link(Fiber fiber, WaitEdge edge) {
    linkedEdge = edge;
    // Publish this registration's wait-index edge in the same critical
    // section as the park, so the death drain under the same lock either
    // sees the waiter or is strictly ordered before the park. Idempotent
    // with arrangePark's explicit link for this same instance, and prunes
    // any stale edge when the sender re-parks: generic Fiber.park with a
    // ThrowToBlocker indexes exactly like arrangePark. A cross-scheduler
    // replacement prunes the previous foreign index as well as this one and
    // unlinks the prior blockedOn through its owning scheduler, before this
    // registration links. Reentrant under RtsLock.LOCK (callers already hold
    // it); no new lock, no new order.
    boolean doPost;
    synchronized (RtsLock.LOCK) {
      Scheduler.pruneReplacedThrowToWait(fiber, this, scheduler.throwToWaitIndex);
      scheduler.throwToWaitIndex.link(message.target(), fiber, this);
      fiber.lastThrowToWaitIndex = scheduler.throwToWaitIndex;
      // B3: the exactly-once post flips under the same lock that orders the
      // park (no volatile CAS): the winner posts after the section; a
      // re-park re-link finds posted and posts nothing.
      doPost = !posted;
      posted = true;
    }
    if (doPost) {
      scheduler.postToOwner(message.target(), message);
    }
  }

  /**
   * Sender kill / cancel: CAS PENDING→REVOKED. Does not touch the target's
   * pending list (design §4). Returns REMOVED when the revoke wins; LOST when
   * raise/death already claimed the request (wake in flight).
   */
  @Override
  public CancelResult cancel(Fiber fiber, Object token) {
    synchronized (RtsLock.LOCK) {
      if (linkedEdge != null && token != null && token != linkedEdge) {
        return CancelResult.LOST;
      }
      if (request != null && request.claimRevoked()) {
        if (token instanceof WaitEdge we) {
          we.tryCancel();
        }
        // Revoke wins while the sender is blocked: the wait ends here (the
        // cancelling leg unparks the sender in this same critical section),
        // so drop ONLY this registration's wait-index edge promptly. A
        // newer ThrowToBlocker for the same (target, sender) keeps its own
        // edge. LOST leaves the edge for the raise/death winner's leg.
        // Idempotent.
        scheduler.throwToWaitIndex.unlink(message.target(), fiber, this);
        return CancelResult.REMOVED;
      }
      return CancelResult.LOST;
    }
  }

  /**
   * Harness / Scheduler park: publish BlockedOnMsgThrowTo under {@link RtsLock}
   * without requiring a prior {@link ResumePoint} (throwTo returns "blocked"
   * without {@code sender.next}; production Code parks via {@link Fiber#park}).
   */
  static void arrangePark(Fiber sender, ThrowToBlocker blocker) {
    if (sender == null || blocker == null) {
      throw rejectNull("arrangePark");
    }
    synchronized (RtsLock.LOCK) {
      Scheduler sched = sender.scheduler;
      if (sched != null) {
        int id = sender.capId;
        if (id >= 0 && id < sched.caps.size()) {
          sched.caps.get(id).runq.remove(sender);
          if (sender.runQueueCap == id) {
            sender.runQueueCap = -1;
          }
        }
      }
      WaitEdge edge =
          new WaitEdge(
              WaitEdge.Kind.THROWTO_SENDER,
              WaitEdge.EdgeClass.RESOURCE_TO_WAITER,
              blocker.target(),
              sender,
              sender.id);
      // Cross-scheduler replacement re-park (Wave 8-1 P2): prune the
      // sender's previous foreign index and unlink the prior blockedOn
      // through its owning scheduler before this registration links
      // (link below repeats this idempotently).
      Scheduler.pruneReplacedThrowToWait(sender, blocker, blocker.scheduler.throwToWaitIndex);
      blocker.link(sender, edge);
      // D-159: a killThread# BLOCK must not leak direct-call depth. Codegen's
      // direct-call BLOCK arm ireturns without leaveDirect because
      // Fiber.park zeroes directDepth; killThread returns BLOCK via this
      // park without Fiber.park, so zero here under the same lock before
      // publishing BLOCKED.
      sender.directDepth = 0;
      sender.blockedOn = blocker;
      sender.waitToken = edge;
      sender.state = FiberState.BLOCKED;
      // B3: no second index link here. blocker.link above already published
      // this exact registration (same target, sender, blocker) in this same
      // critical section and recorded the index; a repeat link would hit the
      // idempotent triple-match return with nothing left to prune (the whole
      // method holds RtsLock, so no wait could interleave between the two).
      // The generic Fiber.park path likewise links exactly once.
    }
  }
}
