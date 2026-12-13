// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicReference;
import java.util.function.Consumer;

/**
 * Terminal transfer for the pinned {@code forkOS_entry} safe foreign call
 * ({@code GHC.Internal.Conc.Bound.runInBoundThread1}: {@code ccall safe
 * "forkOS_entry"}, {@code [addr, void#] -> []}, the {@code StablePtr (IO ())}
 * carrier of {@code action_plus}). This is NOT
 * {@link ThreadOps#forkOS_entry(ThreadOps.ForkOsThread)} (the carrier-side
 * bracket open, association argument, own-carrier only, returns the child):
 * the pinned site can neither supply nor consume that shape.
 *
 * <p>Semantics (pinned {@code Bound.hs}): de-reference the stable carrier
 * and run {@code action_plus} to completion on a bound carrier exactly
 * once; only then does the current Haskell thread resume -- pinned
 * {@code bracket} frees the carrier and reads the result ref the action
 * wrote, so resume must observe the ref already initialized. Haskell-level
 * exceptions of the action stay data inside {@code action_plus}'s {@code
 * try} (the IORef): the child then terminates cleanly at the Java level
 * and the parent resumes normally to read it. A Java-level child failure
 * is never a synthetic success: the parent is faulted (its {@code fault}
 * is recorded under {@code RtsLock} before the wake posts, so the owner's
 * foreign-fault arm terminates it instead of resuming it into the
 * never-written ref) and then woken exactly once -- never a hang.
 *
 * <p>Mechanism (no new scheduler hooks; scheduler API unchanged): the
 * parent parks FIRST ({@link Fiber#parkResourceLocked} under {@link
 * RtsLock#LOCK} on a private {@link Lane}); only a committed park starts
 * the dedicated bound carrier, so a failed park spawns no runnable child
 * (the unstarted publication is rolled back and the refusal propagates
 * synchronously). The child runs through the existing association and
 * {@link Dispatcher#runBoundCarrier} loop between the existing
 * entry/exit bracket. Settlement is reported by {@code ThreadOps} only
 * after that bracket settles -- success only after {@code forkOS_exit}
 * returns -- and posted exactly once (edge {@code tryAwake} under {@code
 * RtsLock} plus one {@link MessageWakeup} via {@code postToOwner}): the
 * parent can never resume ahead of carrier exit, and a refused exit,
 * a faulted or stopped child (any non-{@code DONE} terminal status, a
 * still-live child fiber, or a recorded child fault), or a failed
 * carrier start all fault the parent instead. Neither carrier blocks on
 * the other, and there is no nested {@code Dispatcher.run}: the parent
 * carrier is freed at {@code BLOCK} (safe-call capability release) and
 * resumes through its installed resume point (the generated
 * suspending-call wrapper installs {@code ContinueResume} before this
 * call).
 *
 * <p>Lifetime/masks: the carrier is de-referenced before any mutation, so
 * a null/foreign/freed carrier, a DONE/schedulerless/already-bound parent,
 * a non-RUNNING parent, or a parent without a resume point all refuse
 * loudly with nothing spawned and nothing parked. The wait lane is
 * {@link Interruptibility#UNINTERRUPTIBLE} (pinned {@code safe}, not
 * {@code interruptible}): a {@code throwTo} landing during the entry is
 * deferred to the parent's return, exactly as for a safe foreign call;
 * the child is never cancelled by it and still runs exactly once. The
 * child's mask is whatever the existing forkOS child creation installs.
 */
public final class BoundEntryOps {
  private BoundEntryOps() {}

  /** Park the parent on {@code lane} until the bound child carrying the de-referenced action terminates. */
  static final class Lane implements Blocker {
    private Fiber linkedFiber;
    private WaitEdge linkedEdge;

    boolean matches(Fiber f, WaitEdge edge) {
      return linkedFiber == f && linkedEdge == edge;
    }

    @Override
    public Interruptibility interruptibility() {
      return Interruptibility.UNINTERRUPTIBLE;
    }

    @Override
    public void link(Fiber fiber, WaitEdge edge) {
      if (fiber == null || edge == null) {
        throw refuse("lane link on null fiber/edge");
      }
      if (edge.waiter != fiber || edge.resource != this) {
        throw refuse("lane link edge is not this lane's edge for the parking fiber");
      }
      if (linkedFiber != null) {
        throw refuse("lane link while a waiter is already linked");
      }
      linkedFiber = fiber;
      linkedEdge = edge;
    }

    @Override
    public CancelResult cancel(Fiber fiber, Object token) {
      synchronized (RtsLock.LOCK) {
        if (linkedFiber != fiber || linkedEdge != token) {
          return CancelResult.LOST;
        }
        if (linkedEdge.state() != WaitEdge.State.BLOCKED) {
          return CancelResult.LOST;
        }
        // Safe (not interruptible) call in flight: defer to its return.
        return CancelResult.NOT_INTERRUPTIBLE;
      }
    }

    @Override
    public void afterWake(Fiber fiber, Object token) {
      synchronized (RtsLock.LOCK) {
        if (linkedFiber == fiber && linkedEdge == token) {
          linkedFiber = null;
          linkedEdge = null;
        }
      }
    }
  }

  /**
   * {@code forkOS_entry(Fiber, Object) -> int} ABI status: de-references
   * {@code stableCarrier} via {@link StablePtrOps#deRef}, parks {@code
   * current}, starts the bound child running that action, and returns
   * {@link Abi#BLOCK} (the generated suspending wrapper resumes the
   * parent at its resume point after the wake). Fail-closed before any
   * spawn/park on every refusal above. A failed park propagates
   * synchronously with the carrier never started (no child action). A
   * failed carrier start faults the already-parked parent and wakes it
   * exactly once, still returning {@link Abi#BLOCK} so the fault is
   * observed by the owner's dispatch, never by resuming into the
   * unwritten result ref.
   */
  public static int enter(Fiber current, Object stableCarrier) {
    Object action = StablePtrOps.deRef(stableCarrier);
    if (current == null) {
      throw refuse("null current fiber");
    }
    if (current.state == FiberState.DONE) {
      throw refuse("current fiber is DONE");
    }
    if (current.scheduler == null) {
      throw refuse("current fiber has no scheduler");
    }
    if (current.osBound) {
      throw refuse("current fiber is already bound (pinned legs run the action directly)");
    }
    if (current.state != FiberState.RUNNING) {
      throw refuse("current fiber is not RUNNING (state=" + current.state + ")");
    }
    if (!Dispatcher.hasResumeNext(current.next)) {
      throw refuse("current fiber has no resume point in next");
    }
    Lane lane = new Lane();
    WaitEdge edge = new WaitEdge(WaitEdge.Kind.BOUND_ENTRY, WaitEdge.EdgeClass.RESOURCE_TO_WAITER,
        lane, current, 0L);
    AtomicBoolean settled = new AtomicBoolean();
    AtomicReference<ThreadOps.ForkOsThread> self = new AtomicReference<>();
    Runnable body = () -> {
      ThreadOps.ForkOsThread a = self.get();
      int st = Dispatcher.runBoundCarrier(a.fiber(), a.task());
      // DONE alone is not proof: a scheduler stopped before/during the
      // child returns its last terminal (DONE by default) with the
      // child still live and its result ref unwritten. Success is
      // exactly: terminal DONE, child DONE, no recorded child fault.
      // Haskell exceptions never reach here (action_plus's try holds
      // them as IORef data and the child ends clean DONE).
      String childFault = a.fiber().faultMessage();
      if (st != Abi.DONE || a.fiber().state != FiberState.DONE || childFault != null) {
        throw refuse("bound child terminated status=" + st
            + " state=" + a.fiber().state + " fault=" + childFault);
      }
    };
    // ThreadOps reports only after forkOS_exit settles: null failure
    // after a successful exit wakes the parent; any failure faults it.
    Consumer<Throwable> outcome = failure -> settleParent(current, edge, settled, failure);
    ThreadOps.ForkOsThread association =
        ThreadOps.forkOS_createThread(current, action, body, outcome);
    self.set(association);
    try {
      synchronized (RtsLock.LOCK) {
        Fiber.parkResourceLocked(current, lane, edge);
      }
    } catch (RuntimeException | Error e) {
      // Park failed before the carrier starts: the child can never run.
      // Roll the unstarted publication back and refuse synchronously;
      // no wake is owed (the parent was never parked by this call).
      ThreadOps.rollbackUnstartedCarrier(association, e);
      throw e;
    }
    try {
      association.carrier().start();
    } catch (RuntimeException | Error e) {
      ThreadOps.rollbackUnstartedCarrier(association, e);
      settleParent(current, edge, settled, refuse("bound carrier failed to start", e));
    }
    return Abi.BLOCK;
  }

  /**
   * Settle the parent exactly once: on failure, record the parent's
   * fault under {@code RtsLock} BEFORE the edge settles and the wake
   * posts (the owner then terminates the parent via its foreign-fault
   * arm instead of resuming it); on success, simply wake it. A DONE
   * parent is never re-faulted.
   */
  private static void settleParent(
      Fiber parent, WaitEdge edge, AtomicBoolean settled, Throwable failure) {
    if (!settled.compareAndSet(false, true)) {
      return;
    }
    boolean awoke;
    synchronized (RtsLock.LOCK) {
      if (failure != null && parent.state != FiberState.DONE) {
        parent.fault("BoundEntryOps.enter: bound child failed: " + failure);
      }
      awoke = edge.tryAwake();
    }
    if (awoke && parent.scheduler != null) {
      parent.scheduler.postToOwner(parent, new MessageWakeup(parent, edge));
    }
  }

  private static IllegalStateException refuse(String what) {
    return new IllegalStateException("REFUSED: BoundEntryOps.enter: " + what);
  }

  private static IllegalStateException refuse(String what, Throwable cause) {
    IllegalStateException e = refuse(what);
    e.initCause(cause);
    return e;
  }
}
