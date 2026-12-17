// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.concurrent.atomic.AtomicReference;
import java.util.function.Consumer;

/**
 * Fork-family ops home (ADR 0023): the {@code threadStatus#} status mapping.
 *
 * <p>Returns {@code (status, cap, locked)} with pinned numbers: {@code
 * status} is a {@code rts/Constants.h} {@code why_blocked} value for live
 * fibers ({@code NotBlocked 0}, {@code BlockedOnMVar 1}, {@code
 * BlockedOnBlackHole 2}, {@code BlockedOnRead 3}, {@code BlockedOnWrite 4},
 * {@code BlockedOnDelay 5}, {@code BlockedOnSTM 6}, {@code
 * BlockedOnCCall 10}, {@code BlockedOnCCall_Interruptible 11}, {@code
 * BlockedOnMsgThrowTo 12}, {@code BlockedOnMVarRead 14}) or the {@code
 * PrimOps.cmm} finished rows ({@code 16} clean, {@code 17} faulted); {@code
 * cap} is the owning capability; {@code locked} is the {@code
 * capabilityLocked} flag only, never {@code osBound} (ADR 0023 §5). Kinds
 * {@code 7} ({@code DoProc}) and {@code 13} ({@code Migrating}) have no JVM
 * analogue and are never produced.
 *
 * <p>Mapping key: DONE reads the fault row first (pinned precedence of
 * {@code what_next} over {@code why_blocked}); RUNNING and READY read
 * {@code 0}; BLOCKED classifies the fiber's {@link WaitEdge} kind ({@code
 * MVAR→1}, {@code BLACK_HOLE→2}, {@code NIO→3}, {@code TIMER→5}, {@code
 * STM_RETRY→6}, {@code THROWTO_SENDER→12}, {@code SAFE_STRERROR→10}).
 * {@code NIO} maps to read ({@code
 * 3}) because {@link NioWait#waitReadable} is the only NIO entry
 * (read-side); a write-side NIO wait must extend this mapping. {@code
 * BOUND_PARK} and {@code STABLE_PTR} have no pinned analogue and refuse
 * loudly.
 *
 * <p>Wake-race rule (author resolution of the reviewer-flagged two-cap
 * race; sealed distinction/probe owed by the reviewer): the wake path
 * clears {@code blockedOn} and {@code waitToken} before publishing READY,
 * so a concurrent plain read can observe a BLOCKED fiber with a missing
 * token. Like pinned (a plain racy scalar, no block-info dereference),
 * this mapping always returns a scalar and never locks: a missing token
 * with a present {@code blockedOn} classifies by resource type (the legacy
 * and torn-window fallback); missing both means no wait resource is
 * attached and reads {@code 0} (the settled not-blocked direction). A
 * non-edge token or an unknown resource type refuses loudly (protocol
 * tripwires, not quiet defaults). FFI {@code 10} is produced by the
 * first FFI wait (SAFE strerror, ADR 0023 §6); {@code 11} still has no
 * producer.
 *
 * <p>Known gap (ADR 0023 H4): MVar <em>read</em> vs take has no outside
 * signal, so read reports {@code 1} until the coordinator-owned additive
 * MVar signal lands; {@code 14} is never produced before then.
 *
 * <p>Reads are plain and relaxed (pinned status is explicitly racy; torn
 * snapshots are native-faithful) and never mutate the fiber.
 *
 * <p>Null/dead-TSO policy (pixel w188-05): {@link #myThreadId} fails closed
 * on a null fiber and stays DONE-tolerant (a {@code ThreadId#} names its
 * TSO even after termination, so the canonical holder resolves on any
 * state); {@link #isTerminated} is the dead-TSO predicate for callers that
 * must refuse post-DONE mutation; {@link #status} maps DONE fibers to the
 * pinned finished rows instead of reading wait state.
 *
 * <p>forkOS association (pixel w276, INV-FFI-002/INV-RTS-001): {@link
 * #forkOS_createThread} forks the child, flags it {@code osBound}, attaches
 * its {@link BoundTask}, and registers the task with the scheduler inside
 * ONE {@link RtsLock#LOCK} section -- every dequeue path holds that lock,
 * so no carrier can observe (let alone dispatch) the child in its brief
 * unbound window. An attach/registration failure rolls the publication
 * back under the same lock (dequeued, unflagged, DONE; never dispatched)
 * and rethrows. The dedicated carrier is created (not started) before the
 * lock and named for the child once its id exists; the scheduler dequeue
 * paths refuse the bound child on every carrier but its own (see
 * {@code Scheduler} bound-task registry), so there is no unbound fallback.
 * {@link #forkOS_entry} is the carrier-side bracket open (carrier thread
 * only); the bound-carrier dispatch loop runs the child on that carrier
 * between entry and {@link #forkOS_exit}: the two-arg association and
 * {@link #forkOSCreateThread} install it as the carrier body by default
 * ({@code Dispatcher.runBoundCarrier} -- bound-only dequeue, exactly-once
 * claim, never unbound), while the three-arg form keeps an explicit
 * integrator body. The package-private outcome form additionally
 * reports the carrier's terminal outcome to its consumer exactly once,
 * and only after {@link #forkOS_exit} has run: a null failure means the
 * body completed AND the exit bracket succeeded, so a waiter woken on
 * null observes a fully exited carrier; any non-null failure names the
 * primary (entry, body, or exit) failure. {@code forkOS_exit}'s detach
 * refusal keeps the scope entered rather than silently unbinding under
 * an outstanding transfer. {@link
 * #isCurrentThreadBound(Fiber, BoundTask, BoundThread)} is the composed
 * {@code isCurrentThreadBound#} proof: the {@code osBound} flag AND the
 * task's carrier identity AND an entered bound scope on the calling
 * thread -- a flagged fiber evaluated off its carrier answers {@code 0}.
 */
public final class ThreadOps {
  private ThreadOps() {}

  /** Pinned {@code NotBlocked}: running, ready, and detached waits. */
  public static final int NOT_BLOCKED = 0;
  /** Pinned {@code BlockedOnMVar}: take, put, and (gap) read. */
  public static final int BLOCKED_ON_MVAR = 1;
  /** Pinned {@code BlockedOnBlackHole}. */
  public static final int BLOCKED_ON_BLACK_HOLE = 2;
  /** Pinned {@code BlockedOnRead}: every NIO wait is read-side. */
  public static final int BLOCKED_ON_READ = 3;
  /** Pinned {@code BlockedOnWrite}: fd-wait write-side parks. */
  public static final int BLOCKED_ON_WRITE = 4;
  /** Pinned {@code BlockedOnDelay} (timer). */
  public static final int BLOCKED_ON_DELAY = 5;
  /** Pinned {@code BlockedOnSTM}. */
  public static final int BLOCKED_ON_STM = 6;
  /** Pinned {@code BlockedOnMsgThrowTo}: throwTo sender wait. */
  public static final int BLOCKED_ON_MSG_THROWTO = 12;
  /** Pinned {@code BlockedOnCCall}: SAFE foreign call in flight. */
  public static final int BLOCKED_ON_C_CALL = 10;
  /** Finished cleanly ({@code PrimOps.cmm} row). */
  public static final int FINISHED = 16;
  /** Finished faulted ({@code PrimOps.cmm} row). */
  public static final int DIED = 17;

  /**
   * {@code pthread_create}-style refusal for {@link #forkOSCreateThread}:
   * invalid stable carrier, action, or parent (EINVAL). The pinned
   * Haskell leg checks only {@code err /= 0}, then fails.
   */
  public static final int FORKOS_EINVAL = 22;
  /** {@code pthread_create}-style refusal: the carrier could not be started (EAGAIN). */
  public static final int FORKOS_EAGAIN = 11;

  /**
   * {@code myThreadId#}: the canonical holder for the running fiber.
   * Fail-closed on null (generated code never passes null); DONE-tolerant:
   * the holder names its fiber on every state, so a fiber observed DONE
   * still resolves through the H4 sole creation site.
   */
  public static ThreadId myThreadId(Fiber current) {
    if (current == null) {
      throw refuseNullCurrent();
    }
    return ThreadId.forFiber(current);
  }

  /**
   * Dead-TSO predicate: true exactly when the holder's fiber is DONE.
   * Mutating entries consult this (or refuse DONE inline) instead of
   * writing into a terminated TSO.
   */
  public static boolean isTerminated(ThreadId holder) {
    if (holder == null) {
      throw refuseNullHolder();
    }
    Fiber f = holder.fiber;
    if (f == null) {
      throw refuseNullFiber();
    }
    // Check-and-use is one RtsLock section (See Note [ThreadId Holder
    // Check/Use Atomicity] in ThreadLabelOps): retirement and carrier checkout mutate
    // (retired, watermark, fiber state) only under this lock, so the
    // authentic-retired verdict and the state read can never straddle a
    // recycle into the replacement generation.
    synchronized (RtsLock.LOCK) {
      if (holder.isAuthenticRetiredFor(f)) {
        // Authentic-retired stale generation: terminated by definition,
        // even when the recycled shell now serves a live replacement (See
        // Note [ThreadId Lifetime Retirement] in ThreadId).
        return true;
      }
      if (holder.retired) {
        throw refuseUnauthenticRetired();
      }
      return f.state == FiberState.DONE;
    }
  }

  /**
   * The {@code (status, cap, locked)} triple for the holder's fiber as a
   * fresh three-element array. Relaxed reads only; never mutates; always a
   * scalar except on protocol tripwires (see class javadoc).
   */
  public static int[] status(ThreadId holder) {
    if (holder == null) {
      throw refuseNullHolder();
    }
    Fiber f = holder.fiber;
    if (f == null) {
      throw refuseNullFiber();
    }
    // Check-and-use atomicity: see {@link #isTerminated} (See Note [ThreadId
    // Holder Check/Use Atomicity] in ThreadLabelOps).
    synchronized (RtsLock.LOCK) {
      if (holder.isAuthenticRetiredFor(f)) {
        // Frozen terminal triple (See Note [ThreadId Lifetime Retirement] in
        // ThreadId): never report the replacement generation's cap/locked.
        return new int[] {
          holder.terminalStatus, holder.terminalCap, holder.terminalLocked ? 1 : 0
        };
      }
      if (holder.retired) {
        throw refuseUnauthenticRetired();
      }
      return statusLocked(f);
    }
  }

  /** Live-generation status triple; caller holds {@link RtsLock#LOCK}. */
  private static int[] statusLocked(Fiber f) {
    int cap = f.capId;
    int locked = f.capabilityLocked ? 1 : 0;
    FiberState st = f.state;
    int status;
    if (st == FiberState.DONE) {
      status = f.faultMessage() != null ? DIED : FINISHED;
    } else if (st == FiberState.BLOCKED) {
      status = blockedStatus(f);
    } else {
      status = NOT_BLOCKED;
    }
    return new int[] {status, cap, locked};
  }

  /**
   * Cold unauthentic-retired refusal (B3 discipline): a holder claiming
   * retirement outside its fiber's watermark is forged; neither its frozen
   * snapshot nor the live (possibly replacement) fiber may be trusted.
   */
  private static IllegalStateException refuseUnauthenticRetired() {
    return new IllegalStateException(
        "ThreadOps: retired ThreadId# holder is not authentic-retired for its fiber");
  }

  private static int blockedStatus(Fiber f) {
    Object t = f.waitToken;
    if (t == null) {
      return detachedStatus(f);
    }
    if (!(t instanceof WaitEdge edge)) {
      throw new IllegalStateException(
          "ThreadOps.status: waitToken is not a WaitEdge");
    }
    // Switch expression: a future tenth Kind fails compilation until mapped.
    // B3: the unmapped-kind diagnostic lives in a cold builder so the hot
    // entry carries zero invokedynamic string concats.
    return switch (edge.kind) {
      case MVAR -> BLOCKED_ON_MVAR;
      case BLACK_HOLE -> BLOCKED_ON_BLACK_HOLE;
      case NIO -> BLOCKED_ON_READ;
      case TIMER -> BLOCKED_ON_DELAY;
      case STM_RETRY -> BLOCKED_ON_STM;
      case THROWTO_SENDER -> BLOCKED_ON_MSG_THROWTO;
      case SAFE_STRERROR -> BLOCKED_ON_C_CALL;
      case FD_READ -> BLOCKED_ON_READ;
      case FD_WRITE -> BLOCKED_ON_WRITE;
      case OFD_LOCK, SAFE_OPEN, PROCESS_WAIT, SEMAPHORE_WAIT, SIGNAL_WAIT, BOUND_ENTRY, SAFE_ADJUSTOR -> BLOCKED_ON_C_CALL;
      case BOUND_PARK, STABLE_PTR -> throw noPinnedStatus(edge.kind);
    };
  }

  /**
   * Missing-token fallback: classify by attached resource, or {@code 0}
   * when no wait resource is attached (wake in flight; the settled
   * direction). Unknown resource types refuse loudly.
   */
  private static int detachedStatus(Fiber f) {
    Object b = f.blockedOn;
    if (b == null) {
      return NOT_BLOCKED;
    }
    if (b instanceof MVar) {
      return BLOCKED_ON_MVAR;
    }
    if (b instanceof Thunk) {
      return BLOCKED_ON_BLACK_HOLE;
    }
    if (b instanceof NioWait.Registration) {
      return BLOCKED_ON_READ;
    }
    if (b instanceof TimerService.Handle) {
      return BLOCKED_ON_DELAY;
    }
    if (b instanceof TVar || b instanceof StmRetryGroup) {
      return BLOCKED_ON_STM;
    }
    if (b instanceof Fiber) {
      // Legacy harness pin (sender.blockedOn == target Fiber, still
      // recognized by Scheduler throwTo-ack): a throwTo sender wait.
      return BLOCKED_ON_MSG_THROWTO;
    }
    if (b instanceof ThrowToBlocker) {
      return BLOCKED_ON_MSG_THROWTO;
    }
    if (b instanceof StrerrorOps.StrerrorLane
        || b instanceof SemaphoreWaitOps.SemaphoreLane
        || b instanceof ProcessWaitOps.ProcessLane
        || b instanceof SignalWaitOps.SignalLane
        || b instanceof MallocOps.AdjustorLane
        || b instanceof BoundEntryOps.Lane
        || b instanceof OfdWaitOps.OfdLane
        || b instanceof OpenRequestOps.OpenLane
        || b instanceof SafeIoOps.SafeIoLane
        || b instanceof BoundTask.BoundTaskLane) {
      return BLOCKED_ON_C_CALL;
    }
    if (b instanceof FdWaitOps.FdWaitLane lane) {
      return lane.statusOf(f);
    }
    throw unmappedBlockedOn(b);
  }

  /**
   * One forkOS association: the bound child fiber, its {@link BoundTask},
   * its {@link BoundThread} scope, and its dedicated (unstarted at
   * creation) platform carrier thread. All four are fixed at creation;
   * nulls refuse in the canonical constructor.
   */
  public record ForkOsThread(Fiber fiber, BoundTask task, BoundThread bound, Thread carrier) {
    public ForkOsThread {
      if (fiber == null) {
        throw refuseNullForkOs("ThreadOps.ForkOsThread fiber");
      }
      if (task == null) {
        throw refuseNullForkOs("ThreadOps.ForkOsThread task");
      }
      if (bound == null) {
        throw refuseNullForkOs("ThreadOps.ForkOsThread bound");
      }
      if (carrier == null) {
        throw refuseNullForkOs("ThreadOps.ForkOsThread carrier");
      }
    }
  }

  /**
   * {@code forkOS_createThread} with the bound-carrier dispatch loop as
   * the carrier body: starting the carrier runs the child to termination
   * on its own thread between {@link #forkOS_entry}/{@link #forkOS_exit}.
   * The carrier is still NOT started here; the caller starts it once.
   */
  public static ForkOsThread forkOS_createThread(Fiber parent, Object action) {
    return forkOS_createThread(parent, action, null, true);
  }

  /**
   * {@code forkOS_createThread}: fork {@code action} from a live,
   * scheduler-owned {@code parent} and, inside ONE {@link RtsLock#LOCK}
   * section, flag the child {@code osBound}, attach its fresh {@link
   * BoundTask} to a fresh dedicated platform carrier, and register the
   * task with the scheduler -- so the child is never dispatchable
   * unbound on any carrier. The carrier thread is created (its target
   * brackets {@code carrierBody} with {@link #forkOS_entry}/{@link
   * #forkOS_exit}) but NOT started here: the caller starts it exactly
   * once; until then the Scheduler dequeue paths leave the child queued
   * for its own carrier only. A null {@code carrierBody} here is
   * association-proof only (entry/exit, no dispatch); the two-arg form
   * substitutes the bound-carrier dispatch loop.
   * Validation (null parent/action, DONE parent, schedulerless parent)
   * precedes any fork or thread creation; an attach/registration failure
   * rolls the whole publication back under the same lock
   * ({@code Scheduler.rollbackForkLocked}) before rethrowing. Scheduling
   * remains an RTS concept (INV-RTS-001): no Java interruption or virtual
   * thread is involved in the carrier's lifecycle.
   */
  public static ForkOsThread forkOS_createThread(Fiber parent, Object action, Runnable carrierBody) {
    return forkOS_createThread(parent, action, carrierBody, false, null);
  }

  /**
   * As {@link #forkOS_createThread(Fiber, Object, Runnable)} with an
   * explicit carrier body, plus a terminal-outcome report: {@code
   * carrierOutcome} is invoked exactly once on the carrier thread after
   * the entry/body/exit bracket settles (and after the entry-failure
   * rollback, when entry itself failed) -- with null iff the body
   * completed and {@link #forkOS_exit} succeeded, else with the primary
   * failure (an exit failure following a body failure rides suppressed
   * on it). A consumer failure never replaces the primary: it is
   * suppressed onto it (or becomes it, on the success path) before the
   * carrier rethrows. When the consumer accepts the settled primary
   * normally, the carrier does not rethrow it: the consumer has already
   * handled and reported that failure (the sole consumer faults the
   * parked parent), so rethrowing would only dump a second, uncaught
   * stack trace for the same failure. The exceptions are fatal
   * {@link VirtualMachineError}s, which always propagate uncaught, and
   * consumer failures, which are never consumed. Outcome-free carriers
   * (every other form) keep the unconditional rethrow. Package-private:
   * the synchronous-wait integrator ({@code BoundEntryOps}) is the only
   * consumer; the scheduler API is unchanged.
   */
  static ForkOsThread forkOS_createThread(
      Fiber parent, Object action, Runnable carrierBody, Consumer<Throwable> carrierOutcome) {
    return forkOS_createThread(parent, action, carrierBody, false, carrierOutcome);
  }

  private static ForkOsThread forkOS_createThread(
      Fiber parent, Object action, Runnable carrierBody, boolean loopWhenNull) {
    return forkOS_createThread(parent, action, carrierBody, loopWhenNull, null);
  }

  private static ForkOsThread forkOS_createThread(
      Fiber parent, Object action, Runnable carrierBody, boolean loopWhenNull,
      Consumer<Throwable> carrierOutcome) {
    if (parent == null) {
      throw refuseNullForkOs("ThreadOps.forkOS_createThread parent");
    }
    if (action == null) {
      throw refuseNullForkOs("ThreadOps.forkOS_createThread action");
    }
    if (parent.state == FiberState.DONE) {
      throw refuseDoneParent();
    }
    if (parent.scheduler == null) {
      throw refuseNoScheduler();
    }
    BoundThread bound = new BoundThread(parent.scheduler.trace);
    BoundTask task = new BoundTask();
    AtomicReference<ForkOsThread> self = new AtomicReference<>();
    Runnable effectiveBody = carrierBody;
    if (effectiveBody == null && loopWhenNull) {
      effectiveBody = () -> Dispatcher.runBoundCarrier(self.get().fiber(), self.get().task());
    }
    final Runnable body = effectiveBody;
    Thread carrier = new Thread(() -> runBoundCarrier(self.get(), body, carrierOutcome));
    carrier.setDaemon(false);
    Scheduler scheduler = parent.scheduler;
    Fiber child;
    // Scheduler-atomic publication: forkConfigured enqueues under
    // RtsLock (reentrant here); holding the lock across flag+attach+
    // register means every dequeue path observes the child only fully
    // bound and registered -- or not at all (rollback below).
    synchronized (RtsLock.LOCK) {
      child = ForkOps.fork(parent, action).fiber;
      child.osBound = true;
      try {
        task.attach(child, carrier);
        scheduler.registerBoundTaskLocked(child, task);
      } catch (RuntimeException | Error e) {
        // Cancel the claimed child on ANY failed registration: never
        // leave a queued, claimed-but-unregistered fiber behind.
        scheduler.rollbackForkLocked(child);
        throw e;
      }
    }
    carrier.setName("ghcjvm-forkOS-" + child.id);
    ForkOsThread association = new ForkOsThread(child, task, bound, carrier);
    self.set(association);
    return association;
  }

  /**
   * C-style {@code forkOS_createThread(Fiber, Object) -> int} over a real
   * stable-pointer carrier (pinned {@code OSThreads.c}:
   * {@code int forkOS_createThread(HsStablePtr entry)}, {@code 0} on
   * success, the {@code pthread_create} result otherwise; the pinned
   * Haskell leg fails iff the result is nonzero). Resolves {@code
   * stableCarrier} through {@link StablePtrOps#deRef} (runtime-table
   * ownership + carrier/id identity; word-lane carriers included),
   * atomically publishes the bound association with the dispatch-loop
   * carrier body, and starts that carrier exactly once. Returns {@code
   * 0} only when the carrier started. Every refusal is a nonzero errno
   * value with nothing published and no Java exception escaping: an
   * unresolvable carrier, dead/schedulerless parent, or failed start
   * ({@link #FORKOS_EAGAIN}, publication rolled back unpublished) never
   * leaves a dispatchable unbound child and never runs the action twice.
   */
  public static int forkOSCreateThread(Fiber parent, Object stableCarrier) {
    Object action;
    try {
      action = StablePtrOps.deRef(stableCarrier);
    } catch (RuntimeException | Error e) {
      return FORKOS_EINVAL;
    }
    ForkOsThread association;
    try {
      association = forkOS_createThread(parent, action);
    } catch (RuntimeException e) {
      return FORKOS_EINVAL;
    } catch (Error e) {
      return FORKOS_EAGAIN;
    }
    try {
      association.carrier().start();
    } catch (RuntimeException | Error e) {
      rollbackUnstartedCarrier(association);
      return FORKOS_EAGAIN;
    }
    return 0;
  }

  /**
   * Roll back a bound publication whose carrier never started: dequeue
   * the child and publish it DONE under {@link RtsLock#LOCK} (never
   * dispatched bound or unbound), then detach the task on the unstarted
   * carrier identity. Best-effort by construction: both legs are plain
   * field/map surgery on a never-started association.
   */
  private static void rollbackUnstartedCarrier(ForkOsThread association) {
    rollbackUnstartedCarrier(association, null);
  }

  /**
   * As {@link #rollbackUnstartedCarrier(ForkOsThread)}, suppressing any
   * rollback failure onto {@code primary} (when non-null) so the caller's
   * primary failure -- or the int API's errno -- is never replaced by a
   * cleanup {@code Error}.
   */
  static void rollbackUnstartedCarrier(ForkOsThread association, Throwable primary) {
    Scheduler scheduler = association.fiber().scheduler;
    if (scheduler != null) {
      try {
        synchronized (RtsLock.LOCK) {
          scheduler.rollbackForkLocked(association.fiber());
        }
      } catch (Throwable t) {
        if (primary != null) {
          primary.addSuppressed(t);
        }
      }
    }
    try {
      association.task().detach(association.carrier());
    } catch (Throwable t) {
      if (primary != null) {
        primary.addSuppressed(t);
      }
    }
  }

  /**
   * Carrier-side bracket open: entered only on the association's own
   * carrier thread, for its live child fiber. Enters the bound scope and
   * verifies the task's composed proof; a mismatch exits the scope again
   * before refusing, so no half-entered state survives. Returns the child.
   */
  public static Fiber forkOS_entry(ForkOsThread association) {
    if (association == null) {
      throw refuseNullForkOs("ThreadOps.forkOS_entry association");
    }
    if (Thread.currentThread() != association.carrier()) {
      throw refuseForeignCarrier("entry");
    }
    if (association.fiber().state == FiberState.DONE) {
      throw refuseDoneParent();
    }
    association.bound().enter(association.fiber());
    if (!association.task().isCurrentThreadBound(association.fiber(), Thread.currentThread())) {
      association.bound().exit();
      throw refuseEntryMismatch();
    }
    return association.fiber();
  }

  /**
   * Carrier-side bracket close: detaches the task first (refusing while a
   * transfer is outstanding or a slot is installed -- the scope then stays
   * entered, fail-closed, for the caller's finally/ACK path), then exits
   * the bound scope, dropping {@code osBound} and the carrier record.
   */
  public static void forkOS_exit(ForkOsThread association) {
    if (association == null) {
      throw refuseNullForkOs("ThreadOps.forkOS_exit association");
    }
    if (Thread.currentThread() != association.carrier()) {
      throw refuseForeignCarrier("exit");
    }
    if (!association.task().detach(Thread.currentThread())) {
      throw refuseExitOutstanding();
    }
    Scheduler scheduler = association.fiber().scheduler;
    if (scheduler != null) {
      synchronized (RtsLock.LOCK) {
        scheduler.unregisterBoundTaskLocked(association.fiber(), association.task());
      }
    }
    association.bound().exit();
  }

  /**
   * Composed {@code isCurrentThreadBound#}: {@code 1L} exactly when {@code
   * current} is flagged {@code osBound}, is {@code task}'s attached bound
   * fiber on the calling carrier thread, and {@code bound}'s scope is
   * entered on this thread. A null task/bound is no evidence ({@code 0L});
   * a null fiber fails closed like {@link #myThreadId}.
   */
  public static long isCurrentThreadBound(Fiber current, BoundTask task, BoundThread bound) {
    if (current == null) {
      throw refuseNullForkOs("ThreadOps.isCurrentThreadBound fiber");
    }
    if (task == null || bound == null) {
      return 0L;
    }
    boolean proven =
        current.osBound
            && task.isCurrentThreadBound(current, Thread.currentThread())
            && bound.isCurrentThreadBound();
    return proven ? 1L : 0L;
  }

  /**
   * The created carrier's target: bracket {@code body} (the integrator's
   * dispatch loop; null = association proof only) with entry/exit. The
   * body's failure is primary; an exit failure is suppressed onto it.
   */
  private static void runBoundCarrier(ForkOsThread association, Runnable body) {
    runBoundCarrier(association, body, null);
  }

  /**
   * As {@link #runBoundCarrier(ForkOsThread, Runnable)}, reporting the
   * settled primary to {@code carrierOutcome} exactly once after the
   * exit bracket (success is reported only once {@code forkOS_exit}
   * has returned; see the outcome overload of {@code
   * forkOS_createThread}). A primary the consumer accepted normally is
   * not rethrown (fatal {@link VirtualMachineError}s and consumer
   * failures excepted); an absent consumer rethrows it uncaught, as
   * before.
   */
  private static void runBoundCarrier(
      ForkOsThread association, Runnable body, Consumer<Throwable> carrierOutcome) {
    Throwable primary = null;
    boolean entered = false;
    try {
      forkOS_entry(association);
      entered = true;
    } catch (Throwable t) {
      // Entry failed after the carrier started: the claimed child must
      // never be lost registered-but-never-run. Cancel its publication
      // (dequeue + DONE + detach) before the failure propagates; the
      // int API already returned 0, so this rollback is the only
      // cancellation the child will ever get.
      primary = t;
      rollbackUnstartedCarrier(association, primary);
    }
    if (primary == null) {
      try {
        if (body != null) {
          body.run();
        }
      } catch (Throwable t) {
        primary = t;
      }
    }
    try {
      if (entered) {
        forkOS_exit(association);
      }
    } catch (Throwable t) {
      if (primary == null) {
        primary = t;
      } else {
        primary.addSuppressed(t);
      }
    }
    boolean outcomeConsumed = false;
    if (carrierOutcome != null) {
      // Exactly-once terminal report, strictly after the exit bracket
      // above: null only when entry, body, and exit all succeeded.
      try {
        carrierOutcome.accept(primary);
        // A normal return means the consumer handled this primary (the
        // sole consumer faults the parked parent before waking it), so
        // rethrowing below would double-report it as an uncaught carrier
        // trace. Fatal VM errors are never silenced this way, and a
        // consumer that threw did not consume anything (see catch).
        outcomeConsumed = primary != null && !(primary instanceof VirtualMachineError);
      } catch (Throwable t) {
        if (primary == null) {
          primary = t;
        } else if (t != primary) {
          // A consumer rethrowing the primary itself did not consume it;
          // keep the primary (self-suppression would mask it with IAE).
          primary.addSuppressed(t);
        }
      }
    }
    if (outcomeConsumed) {
      return;
    }
    if (primary instanceof RuntimeException re) {
      throw re;
    }
    if (primary instanceof Error err) {
      throw err;
    }
    if (primary != null) {
      throw new RuntimeException(primary);
    }
  }

  /** Cold refusal builders: the hot entries above carry zero string concats. */

  private static NullPointerException refuseNullForkOs(String what) {
    return new NullPointerException(what);
  }

  private static IllegalStateException refuseDoneParent() {
    return new IllegalStateException("ThreadOps.forkOS: dead parent or fiber");
  }

  private static IllegalStateException refuseNoScheduler() {
    return new IllegalStateException("ThreadOps.forkOS_createThread: parent has no scheduler");
  }

  private static IllegalStateException refuseForeignCarrier(String bracket) {
    return new IllegalStateException("ThreadOps.forkOS_" + bracket + ": not the bound carrier");
  }

  private static IllegalStateException refuseEntryMismatch() {
    return new IllegalStateException("ThreadOps.forkOS_entry: task carrier proof mismatch");
  }

  private static IllegalStateException refuseExitOutstanding() {
    return new IllegalStateException("ThreadOps.forkOS_exit: transfer outstanding or slot installed");
  }
  private static NullPointerException refuseNullHolder() {
    return new NullPointerException("ThreadOps.status holder");
  }

  private static NullPointerException refuseNullCurrent() {
    return new NullPointerException("ThreadOps.myThreadId fiber");
  }

  private static NullPointerException refuseNullFiber() {
    return new NullPointerException("ThreadOps.status fiber");
  }

  private static IllegalStateException noPinnedStatus(WaitEdge.Kind kind) {
    return new IllegalStateException("ThreadOps.status: no pinned status for " + kind);
  }

  private static IllegalStateException unmappedBlockedOn(Object blockedOn) {
    return new IllegalStateException(
        "ThreadOps.status: unmapped blockedOn " + blockedOn.getClass().getName());
  }
}
