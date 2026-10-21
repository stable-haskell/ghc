// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * D-015 deferred-migration owner-activity token (production).
 *
 * <p>An owner activity marks the span during which one carrier thread acts as
 * the owner of a capability: drain, dequeue, STM resume, dispatch, status
 * arms, ack, and cleanup. While any activity is live on a capability,
 * {@link Scheduler#migrate} defers requests for fibers owned by that
 * capability instead of moving them; the outermost exit settles (success) or
 * aborts (Throwable escape) the deferred queues.
 *
 * <p>Token API (package-private, no checked-close burden):
 * {@link Scheduler#beginOwnerActivity} opens or same-thread nests a scope,
 * {@link #markNormal} records normal completion, {@link #close} runs in a
 * {@code finally}. Same-thread nesting shares the registration (depth
 * counting); a thread that is not the current holder cannot enter while
 * another thread's activity is live (loud {@link IllegalStateException}).
 *
 * <p>Settlement rules: a nested {@code close} only decrements the depth —
 * the OUTERMOST outcome alone settles or aborts, so a nested exception that
 * {@code runOne} consumes into DONE/fault/ack cleanup still permits normal
 * settlement. An abnormal outermost exit aborts ONLY the pending queues
 * whose fiber's CURRENT capId is that capability (unrelated or already-moved
 * fibers are preserved) and propagates the original Throwable unchanged:
 * {@code close} never throws, never synthesizes runnable state, cleanup, or
 * acks, and never hides the original under close diagnostics.
 *
 * <p>Registration persists while {@link RtsLock#LOCK} is released across
 * dispatch, apply, and native waits: begin/end take the lock only for the
 * counter update; settle/abort take it for the queue work. Administrative
 * record only (like the D-014 dispatch marker): carries no Haskell state
 * and is excluded from semantic-root enumeration.
 */
final class OwnerActivity implements AutoCloseable {
  private final Scheduler scheduler;
  private final Capability capability;
  private boolean normal;
  private boolean closed;

  private OwnerActivity(Scheduler scheduler, Capability capability) {
    this.scheduler = scheduler;
    this.capability = capability;
  }

  /**
   * Open the owner activity on {@code capability} for the current thread, or
   * nest into it when this thread already holds it. Never held across
   * dispatch/apply/wait — only the registration counter update is locked.
   *
   * @throws NullPointerException when scheduler or capability is null
   * @throws IllegalStateException when another thread holds the activity
   */
  static OwnerActivity begin(Scheduler scheduler, Capability capability) {
    if (scheduler == null) {
      throw new NullPointerException("OwnerActivity scheduler");
    }
    if (capability == null) {
      throw new NullPointerException("OwnerActivity capability");
    }
    Thread self = Thread.currentThread();
    synchronized (RtsLock.LOCK) {
      if (capability.ownerActivityDepth == 0) {
        capability.ownerActivityThread = self;
        capability.ownerActivityDepth = 1;
      } else if (capability.ownerActivityThread == self) {
        capability.ownerActivityDepth++;
      } else {
        throw new IllegalStateException(
            "owner activity held by another thread cap=" + capability.id);
      }
    }
    return new OwnerActivity(scheduler, capability);
  }

  /** Normal-completion mark: call exactly on the non-exceptional exit path. */
  void markNormal() {
    normal = true;
  }

  /**
   * Release one nesting level; the outermost release settles (marked normal)
   * or aborts (anything else) the deferred migrations. Never throws: an
   * abort-time bookkeeping failure is traced and the original Throwable
   * keeps propagating; a settle-time failure on a normal path propagates
   * loudly since there is nothing to hide.
   */
  @Override
  public void close() {
    if (closed) {
      return;
    }
    closed = true;
    boolean outermost;
    synchronized (RtsLock.LOCK) {
      int depth = capability.ownerActivityDepth - 1;
      if (depth < 0) {
        depth = 0;
      }
      capability.ownerActivityDepth = depth;
      outermost = (depth == 0);
      if (outermost) {
        capability.ownerActivityThread = null;
      }
    }
    if (!outermost) {
      // Nested release decrements only; the outermost outcome alone settles.
      return;
    }
    if (normal) {
      scheduler.settleOwnerActivity(capability);
    } else {
      try {
        scheduler.abortOwnerActivity(capability);
      } catch (Throwable t) {
        scheduler.trace.add("owner-activity-abort-fault cap=" + capability.id);
      }
    }
  }
}
