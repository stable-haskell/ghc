// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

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
    return f.state == FiberState.DONE;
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
    if (b instanceof TVar) {
      return BLOCKED_ON_STM;
    }
    if (b instanceof ThrowToBlocker) {
      return BLOCKED_ON_MSG_THROWTO;
    }
    if (b instanceof StrerrorOps.StrerrorLane) {
      return BLOCKED_ON_C_CALL;
    }
    if (b instanceof FdWaitOps.FdWaitLane lane) {
      return lane.statusOf(f);
    }
    throw unmappedBlockedOn(b);
  }

  /** Cold refusal builders: the hot entries above carry zero string concats. */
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
